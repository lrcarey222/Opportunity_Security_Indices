# Subsidy-value chart pack: seven NEIS cards (white ground) from scripts/53's subsidy_gdp_comparison.csv, their data,
# and slides.json (headlines and takeaways with the numbers filled in from the data) for
# scripts/57_subsidy_chart_pack_pptx.py, which assembles the deck.
#
#   Rscript scripts/56_subsidy_chart_pack.R
#
# Environment: OPSI_SUBSIDY_CHART_DIR (default data/processed/subsidy_comparison; the pack goes in its chart_pack/
# folder), OPSI_FONT_DIR (a folder holding Roboto-{Regular,Bold,Italic,Medium}.ttf; Arial is used without it).

repo_root <- local({
  fa <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  starts <- c(if (length(fa)) dirname(sub("^--file=", "", fa[1])), getwd())
  for (start in starts) {
    d <- normalizePath(start, winslash = "/", mustWork = FALSE)
    repeat {
      if (dir.exists(file.path(d, "config", "aus_subsidies"))) return(d)
      if (dirname(d) == d) break
      d <- dirname(d)
    }
  }
  stop("Cannot find the repo root (a folder holding config/aus_subsidies).")
})
source(file.path(repo_root, "R", "aus_subsidies", "as_compare.R"))
source(file.path(repo_root, "R", "aus_subsidies", "as_chart_pack.R"))
source(file.path(repo_root, "R", "chart_of_day", "cod_card.R"))
suppressPackageStartupMessages(library(ggplot2))

in_dir <- Sys.getenv("OPSI_SUBSIDY_CHART_DIR", file.path(repo_root, "data", "processed", "subsidy_comparison"))
out_dir <- file.path(in_dir, "chart_pack"); dir.create(file.path(out_dir, "data"), recursive = TRUE, showWarnings = FALSE)
res_f <- file.path(in_dir, "subsidy_gdp_comparison.csv")
if (!file.exists(res_f)) stop("Run scripts/53_chart_subsidy_gdp.R first (no ", res_f, ")")

FAM <- "Arial"; FAM_MEDIUM <- "Arial"
fd <- Sys.getenv("OPSI_FONT_DIR", "")
roboto <- file.path(fd, paste0("Roboto-", c("Regular", "Bold", "Italic", "Medium"), ".ttf"))
if (nzchar(fd) && all(file.exists(roboto))) {
  systemfonts::register_font("Roboto", plain = roboto[1], bold = roboto[2], italic = roboto[3], bolditalic = roboto[2])
  systemfonts::register_font("Roboto Medium", plain = roboto[4], bold = roboto[2])
  FAM <- "Roboto"; FAM_MEDIUM <- "Roboto Medium"
} else message("OPSI_FONT_DIR has no Roboto files: cards use Arial")

INK <- c(primary = "#111827", secondary = "#374151", muted = "#6b7280", grid = "#e5e7eb", faint = "#f3f4f6",
         surface = "#ffffff", hairline = "#d1d5db", placeholder = "#9ca3af")
EYEBROW <- "Energy industrial policy support"

res <- acp_prepare(utils::read.csv(res_f, check.names = FALSE, stringsAsFactors = FALSE))
cs <- acp_country_summary(res)
nat <- cs[!cs$sub, ]; members <- nat[nat$country != "European Union", ]
n_nat <- nrow(nat); all_lab <- sprintf("All %d (USD-weighted)", n_nat)
stage_mix <- acp_mix(res, "stage", nat$country, all_lab)
type_mix <- acp_mix(res, "type", nat$country)
mf <- acp_midstream_frame(cs)
sf <- acp_subnational_frame(cs)

qc <- utils::read.csv(file.path(in_dir, "qc_ceepr_overlap.csv"), stringsAsFactors = FALSE)
qcv <- function(cn) { x <- qc[qc$country == cn & grepl("^All four groups", qc$item), ][1, ]; c(ledger = x$ledger_usd_m / 1e3, ceepr = x$ceepr_usd_m / 1e3) }

# ---- Numbers used in headlines and takeaways ------------------------------------------------------------------------
f2 <- function(x) sprintf("%.2f%%", x); f3 <- function(x) sprintf("%.3f%%", x)
bn <- function(x) if (x >= 10) sprintf("$%.0fbn", x) else if (x >= 1) sprintf("$%.1fbn", x) else sprintf("$%.0fm", 1e3 * x)
g <- function(cn, col, d = cs) d[[col]][d$country == cn]
tot_usd <- sum(nat$net_usd_bn); top4 <- head(nat[order(-nat$net_usd_bn), ], 4)
med <- stats::median(members$net_pct)
w_stage <- stage_mix[stage_mix$country == all_lab, ]; ws <- function(s) w_stage$share[w_stage$stage == s]
mid_low <- sum(stage_mix$share[stage_mix$stage == "Midstream" & stage_mix$country != all_lab] < 0.05)
mid_tot <- sum(mf$mid_usd_bn); mid_tot_sub <- sum(mf$total)
sa <- nat[nat$set_aside_share >= 0.5, ]; sa <- sa[order(-sa$set_aside_share), ]
sf$uplift <- sf$with_sub / sf$national - 1; sf <- sf[order(-sf$uplift), ]
dom <- do.call(rbind, lapply(split(type_mix, type_mix$country), function(x) x[which.max(x$share), ]))
n_dom <- table(dom$type)
us_tax <- type_mix$share[type_mix$country == "United States" & type_mix$type == "Tax credits"]
cn_pur <- type_mix$share[type_mix$country == "China" & type_mix$type == "Purchase and deployment incentives"]
it_pur <- type_mix$share[type_mix$country == "Italy" & type_mix$type == "Purchase and deployment incentives"]
loans <- type_mix[type_mix$type == "Loans and equity (subsidy value)" & type_mix$share >= 0.5, ]

note_base <- paste("Note: subsidy value, 2021-2025 annual average in 2024 US dollars. Grants, production payments, tax benefits, RD&D and purchase",
                   "incentives count in full; loans, guarantees and equity at their below-market element; announcements and unpaid ceilings excluded.",
                   "National governments (EU: EU budget, EU funds and EIB Group, share of EU-27 GDP).")
note_net <- "Net excludes fossil fuel producer support and non-EV vehicle and transport support, shown separately on slide 7."
src <- paste("Source: NEIS Center subsidy-value ledgers built from budget, programme, tax-expenditure and award records for each economy;",
             "IEA energy RD&D budgets; IMF World Economic Outlook (GDP). Method: docs/subsidy-comparison-methodology.md.")

# ---- Cards --------------------------------------------------------------------------------------------------------
render_card <- function(id, plot, body_h, title, subtitle, notes, data, label) {
  ragg::agg_capture(width = COD_CARD$width, height = 16, units = "in", res = 72)
  card <- tryCatch({
    b <- cod_card_body(plot, body_h)
    cod_card(b$grob, b$height, title, subtitle, notes, ink = INK, family = FAM, family_medium = FAM_MEDIUM,
             eyebrow = EYEBROW, label = label)
  }, finally = grDevices::dev.off())
  f <- file.path(out_dir, paste0(id, ".png"))
  ragg::agg_png(f, width = card$width, height = card$height, units = "in", res = 300, background = INK[["surface"]])
  grid::grid.draw(card$grob); grDevices::dev.off()
  utils::write.csv(data, file.path(out_dir, "data", paste0(id, ".csv")), row.names = FALSE)
  message(sprintf("%s: %.2f x %.2f in", id, card$width, card$height))
  list(png = basename(f), width_in = card$width, height_in = card$height)
}

slides <- list()
add <- function(id, plot, body_h, title, subtitle, notes, data, kicker, bullets, implication) {
  notes <- c(notes, src)
  k <- length(slides) + 2   # slide 1 is the title slide
  img <- render_card(id, plot, body_h, title, subtitle, notes, data, label = sprintf("Slide %d", k))
  slides[[length(slides) + 1]] <<- c(list(kind = "chart", id = id, kicker = kicker, bullets = I(bullets), implication = implication), img)
}

add("01_ranking", acp_plot_ranking(res, nat, INK, FAM), 4.35,
    sprintf("Italy's building bonus stands alone; most economies spend %s-%s of GDP", "0.1%", "0.3%"),
    sprintf("Net support for energy and minerals industrial policy, share of GDP, by instrument, %d economies", n_nat),
    c(note_base, note_net, "Italy: mostly the Superbonus building-retrofit tax credit (counted as a purchase incentive)."),
    data = nat[, c("country", "net_pct", "gross_pct", "net_usd_bn")], kicker = "How much",
    bullets = c(sprintf("Median G20 member: %s of GDP a year in net support; Italy %s, Germany %s, France %s.", f2(med), f2(g("Italy", "net_pct")),
                        f2(g("Germany", "net_pct")), f2(g("France", "net_pct"))),
                sprintf("United States %s and China %s (central government) sit in the same band as Indonesia, Canada and South Africa.",
                        f2(g("United States", "net_pct")), f2(g("China", "net_pct"))),
                sprintf("India (%s), Mexico (%s) and Saudi Arabia (%s) spend least relative to their economies.",
                        f2(g("India", "net_pct")), f2(g("Mexico", "net_pct")), f2(g("Saudi Arabia", "net_pct")))),
    implication = "Headline 'subsidy race' comparisons are dominated by a few large European demand programmes; outside them, budget effort is similar across most G20 economies.")

add("02_dollars", acp_plot_dollars(nat, INK, FAM), 4.35,
    sprintf("Four economies provide %.0f%% of the %s a year", 100 * sum(top4$net_usd_bn) / tot_usd, bn(tot_usd)),
    "Net support for energy and minerals industrial policy, USD bn a year (2024 dollars), 2021-2025 average",
    c(note_base, note_net),
    data = nat[, c("country", "net_usd_bn", "net_pct")], kicker = "How much, in dollars",
    bullets = c(sprintf("%s a year in net support across %d economies.", bn(tot_usd), n_nat),
                sprintf("%s: %s.", paste(top4$country, collapse = ", "), paste(vapply(top4$net_usd_bn, bn, ""), collapse = ", ")),
                sprintf("The EU's own budget, funds and EIB add %s on top of member-state spending.", bn(g("European Union", "net_usd_bn")))),
    implication = sprintf("In dollars the contest is between the United States, China and Europe; Japan and France follow at about $10bn, and every other economy is at or below %s.", bn(max(nat$net_usd_bn[!nat$country %in% c(top4$country, "European Union", "Japan", "France")]))))

add("03_stage_mix", acp_plot_stage_mix(stage_mix, INK, FAM, all_lab), 4.45,
    sprintf("%.0f%% of net support goes to deployment; manufacturing gets %.0f%%", 100 * ws("Deployment"), 100 * ws("Midstream")),
    "Net support by supply-chain stage, share of each economy's total, sorted by the midstream share",
    c(note_base, note_net, paste("Upstream: extraction and refining. Midstream: components, assembly and recovery. Not stage-specific: RD&D",
                                 "(IEA budgets carry no stage) and support filed to a technology as a whole.")),
    data = stage_mix, kicker = "Where in the supply chain",
    bullets = c(sprintf("Deployment takes %.0f%% of all net support; midstream manufacturing %.0f%%, upstream mining and refining %.0f%%.",
                        100 * ws("Deployment"), 100 * ws("Midstream"), 100 * ws("Upstream")),
                sprintf("%d of %d economies put under 5%% of net support into the midstream.", mid_low, n_nat),
                "Japan, France and Canada are the exceptions among large economies; half of Saudi Arabia's small total is midstream (PIF credit to Lucid and its Saudi plant)."),
    implication = "On-budget support is overwhelmingly demand pull. Manufacturing and refining capacity leans on tools these ledgers do not count: tariffs, local-content rules, state-bank credit and regulation.")

add("04_midstream", acp_plot_midstream(mf, INK, FAM), 4.35,
    sprintf("National governments give manufacturing %s a year; subnational governments add %s", bn(mid_tot), bn(mid_tot_sub - mid_tot)),
    "Midstream (components, assembly and recovery) support, USD bn a year, national and subnational governments",
    c(note_base, paste("Subnational additions where a state or provincial ledger exists (China, US, Canada, Australia; Brazil, India and Germany partial).",
                       "China: grants reported by listed firms, local tax shares, local SOE equity at its below-market element.")),
    data = mf, kicker = "Manufacturing support",
    bullets = c(sprintf("China's central government: %s a year; with provinces and cities %s.", bn(g("China", "mid_usd_bn")), bn(g("China incl. subnational", "mid_usd_bn"))),
                sprintf("United States: %s federal, %s with states (megadeal packages, abatements).", bn(g("United States", "mid_usd_bn")), bn(g("United States incl. subnational", "mid_usd_bn"))),
                sprintf("Japan (%s) and France (%s) lead the rest; most others are below $0.5bn.", bn(g("Japan", "mid_usd_bn")), bn(g("France", "mid_usd_bn")))),
    implication = sprintf("China's manufacturing support is mostly local (grants, tax shares, SOE equity), so national budget comparisons miss it; CEEPR's firm-level estimate is about %.0f times our ledger.", qcv("China incl. subnational")[2] / qcv("China incl. subnational")[1]))

add("05_instruments", acp_plot_instrument_mix(type_mix, INK, FAM), 4.35,
    "Each economy has a signature instrument",
    "Net support by instrument, share of each economy's total, grouped by its largest instrument",
    c(note_base, note_net, "Purchase and deployment incentives include consumer EV and building-retrofit tax breaks and rebates."),
    data = type_mix, kicker = "How it is delivered",
    bullets = c(sprintf("United States: tax credits are the largest single instrument (%.0f%%).", 100 * us_tax),
                sprintf("China (%.0f%%) and Italy (%.0f%%) work through purchase incentives: NEV purchase-tax exemption, Superbonus.", 100 * cn_pur, 100 * it_pur),
                sprintf("Loans and equity carry most of the value only in %s (PIF lending to Lucid; Eskom's grid share).", paste(loans$country, collapse = " and ")),
                sprintf("Japan leans on RD&D (%.0f%%); the UK, EU and Indonesia on grants.", 100 * type_mix$share[type_mix$country == "Japan" & type_mix$type == "RD&D"])),
    implication = "Instrument choice shapes who benefits: purchase incentives reach whoever sells the product, importers included; production credits and grants reach domestic producers.")

add("06_set_aside", acp_plot_set_aside(nat, INK, FAM), 3.6,
    sprintf("In %s, fossil and conventional-vehicle support dwarfs the clean-energy effort", paste(sa$country[1:2], collapse = " and ")),
    "Gross support split into net (counted) support and the two set-aside segments, share of GDP",
    c(note_base, paste("Fossil fuel producer support: oil, gas and coal, any instrument except RD&D (Pemex, REPETRO, Trans Mountain, Eskom's coal share).",
                       "Non-EV vehicles and transport: South Africa's APDP, Brazil's automotive regimes. Economies with at least 5% set aside.")),
    data = nat[nat$set_aside_share >= 0.05, c("country", "net_pct", "fossil_pct", "transport_pct", "gross_pct", "set_aside_share")], kicker = "What we set aside",
    bullets = c(sprintf("Mexico: %s of GDP gross, %s net (Pemex capital injections and tax relief).", f2(g("Mexico", "gross_pct")), f2(g("Mexico", "net_pct"))),
                sprintf("South Africa: %s gross, %s net (automotive production incentives, Eskom's coal share).", f2(g("South Africa", "gross_pct")), f2(g("South Africa", "net_pct"))),
                sprintf("Canada sets aside %s of GDP, mostly the Trans Mountain pipeline.", f3(g("Canada", "fossil_pct")))),
    implication = "Counted in, set-aside support would put Mexico and South Africa second and third behind Italy; separating it keeps the comparison about the energy transition.")

add("07_subnational", acp_plot_subnational(sf, INK, FAM), 2.75,
    sprintf("Subnational governments add %.0f-%.0f%% to national support", 100 * min(sf$uplift), 100 * max(sf$uplift)),
    "Net support, share of GDP: national government and national plus state, provincial and local governments",
    c(note_base, note_net, paste("Partial: Brazil (Rio Grande do Sul tax data only), India (modelled EV road-tax waivers, two states' incentives),",
                                 "Germany (Laender awards of EUR 10m or more, main programmes). Hollow markers flag partial ledgers.")),
    data = sf, kicker = "State and local support",
    bullets = c(sprintf("Australia +%.0f%% (state energy-company capital, Victoria Solar Homes); Canada +%.0f%% (provincial battery deals).",
                        100 * sf$uplift[sf$country == "Australia"], 100 * sf$uplift[sf$country == "Canada"]),
                sprintf("China +%.0f%%: local grants, tax shares and SOE equity; most of it in manufacturing.", 100 * sf$uplift[sf$country == "China"]),
                sprintf("United States +%.0f%%: large state megadeals, but small next to federal IRA credits.", 100 * sf$uplift[sf$country == "United States"])),
    implication = "Federations and China cannot be compared on national budgets alone; where provinces own utilities or co-fund factories, subnational money changes the picture.")

# ---- Deck text --------------------------------------------------------------------------------------------------------
deck <- list(
  title = "Paying for the energy industrial race",
  subtitle = sprintf("Subsidy value of energy and minerals industrial policy in %d G20 economies and the EU, 2021-2025", n_nat - 1),
  date = format(Sys.Date(), "%B %Y"),
  stats = I(list(list(value = bn(tot_usd), label = "net support a year across the 19 ledgers"),
                 list(value = sprintf("%.0f%%", 100 * ws("Deployment")), label = "of it goes to deployment"),
                 list(value = sprintf("%.0f%%", 100 * ws("Midstream")), label = "to midstream manufacturing"))),
  slides = I(slides),
  implications = I(c(
    sprintf("Effort is less unequal than the headlines: outside Italy, Germany and France most G20 members provide %s-%s of GDP in net support.", "0.1%", "0.3%"),
    sprintf("Money flows to demand, not capacity: %.0f%% to deployment, %.0f%% to manufacturing. Supply-chain goals lean on tools these ledgers do not count: tariffs, local-content rules, state finance.", 100 * ws("Deployment"), 100 * ws("Midstream")),
    "China's central budget looks ordinary; its manufacturing push runs through provincial grants, tax shares and SOE equity, which ledgers only partly capture (about a third of CEEPR's estimate).",
    "Instrument design matters as much as size: purchase incentives reach importers as well as domestic producers; production credits and grants reach only producers.",
    sprintf("Fossil and legacy-auto support still outweighs clean support in %s.", paste(c(paste(head(sa$country, -1), collapse = ", "), tail(sa$country, 1)), collapse = " and ")))),
  caveats = I(c(
    "Ledgers count paid support at subsidy value; announcements, unpaid ceilings, consumer energy-price relief and trade measures are excluded.",
    "Subnational coverage is partial for Brazil, India and Germany; other G20 members have national ledgers only.",
    "China reports no public energy RD&D series to the IEA and its ledger carries none, so its not-stage-specific share is zero.",
    sprintf("QC against CEEPR's manufacturing estimates (batteries, EVs, wind, rare earths): Australia %s vs %s, Canada %s vs %s; the US differs on method (Treasury claims vs CEEPR's production-based credits); China's ledger is about %s of CEEPR's (%s vs %s): below-market equity and undisclosed tax relief are hard to see.",
            bn(qcv("Australia")[1]), bn(qcv("Australia")[2]), bn(qcv("Canada")[1]), bn(qcv("Canada")[2]),
            if (qcv("China incl. subnational")[1] / qcv("China incl. subnational")[2] < 0.4) "a third" else "half",
            bn(qcv("China incl. subnational")[1]), bn(qcv("China incl. subnational")[2])),
    "Exchange rates are annual averages; values are 2024 US dollars."))
)
# NEIS logo for the deck's title slide (white wordmark on the navy ground) and closing slide (ink wordmark).
for (lg in list(c("logo_white.png", "#ffffff"), c("logo_ink.png", INK[["primary"]]))) {
  h <- 0.9; w <- h * COD_LOGO_VIEWBOX[["w"]] / COD_LOGO_VIEWBOX[["h"]]
  ragg::agg_png(file.path(out_dir, lg[1]), width = w, height = h, units = "in", res = 300, background = "transparent")
  grid::grid.draw(cod_card_logo(grid::unit(0, "npc"), grid::unit(1, "npc"), h, lg[2])); grDevices::dev.off()
}
jsonlite::write_json(deck, file.path(out_dir, "slides.json"), auto_unbox = TRUE, pretty = TRUE)
message("Chart pack cards, data and slides.json in ", out_dir)
