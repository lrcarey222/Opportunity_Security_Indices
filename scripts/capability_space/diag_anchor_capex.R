# Industrial Capability Space diagnostics, Output J6 (anchor role): US auto manufacturing as a buyer of capital
# equipment, the investment side that the intermediate Use table (J1) does not attribute to buyers.
#   (a) autos' share of all-industry investment in each equipment asset type, annual (BEA detailed Fixed Assets);
#   (b) autos' share of each commodity's investment purchases in the 1997 capital flow table (single old benchmark);
#   (c) autos' share of robotic-equipment capital expenditure, 2019-2022 (Census ACES);
#   (d) the same equipment industries' intermediate lead-customer shares from J1 (read only), side by side.
# Descriptive only: no scores, no causal reading. Pure helpers: R/capability_space/cs_capex.R.
#
# Usage (from the repo root, after scripts/capability_space/fetch_capex.R):
#   Rscript scripts/capability_space/diag_anchor_capex.R
# Inputs:  outputs/capability_space/observations/{bea_fixed_assets_detail,bea_capital_flow_1997,census_aces_robotics}.csv.gz
#          outputs/capability_space/normalized/bea_fixed_assets_detail/assets.csv.gz,
#          outputs/capability_space/normalized/bea_capital_flow_1997/commodities.csv.gz
#          outputs/capability_space/diagnostics/J_anchor_role/J1_lead_customer_share_2017.csv (read only)
# Outputs: outputs/capability_space/diagnostics/J_anchor_role/J6a_fa_asset_shares.csv, J6a_fa_asset_shares_summary.csv,
#          J6a_fa_asset_shares.png, J6b_capflow_1997_commodity_shares.csv, J6b_capflow_1997.png,
#          J6c_aces_robotics.csv, J6d_intermediate_vs_capital.csv, README_J6.md

suppressPackageStartupMessages(library(ggplot2))

root <- local({
  fa <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  start <- if (length(fa)) dirname(normalizePath(sub("^--file=", "", fa[1]), mustWork = FALSE)) else getwd()
  d <- normalizePath(start, winslash = "/", mustWork = FALSE)
  while (dirname(d) != d && !file.exists(file.path(d, "scripts", "utils", "capability_space_io.R"))) d <- dirname(d)
  d
})
source(file.path(root, "scripts", "utils", "capability_space_io.R"))
cfg <- cs_config(cs_find_root(root))
for (f in c("cs_schema.R", "cs_capex.R")) source(file.path(cfg$root, "R", "capability_space", f))

say <- function(...) message("[diag_anchor_capex] ", ...)
J_DIR <- cs_path(cfg, "diagnostics", "J_anchor_role")
dir.create(J_DIR, recursive = TRUE, showWarnings = FALSE)
AUTO_FA <- "336M"
read_obs <- function(id) {
  f <- cs_path(cfg, "observations", paste0(id, ".csv.gz"))
  if (!file.exists(f)) stop("Missing ", f, ": run scripts/capability_space/fetch_capex.R first")
  readr::read_csv(f, col_types = readr::cols(.default = readr::col_character(), value = readr::col_double(),
                                             uncertainty = readr::col_double()),
                  col_select = c("indicator_id", "classification_code", "period", "value", "status", "uncertainty",
                                 "quality_note", "vintage"), progress = FALSE)
}
pct <- function(x, d = 1) ifelse(is.na(x), "n/a", paste0(formatC(100 * x, format = "f", digits = d), "%"))
num <- function(x) ifelse(is.na(x), "n/a", formatC(x, format = "f", digits = 0, big.mark = ","))
write_csv <- function(df, name) { readr::write_csv(df, file.path(J_DIR, name), na = ""); say("wrote ", name) }

# ---- (a) BEA detailed Fixed Assets: autos' share of investment by equipment asset type ------------------------
say("reading BEA detailed Fixed Assets observations")
fa <- read_obs("bea_fixed_assets_detail")
fa_vintage <- unique(fa$vintage)
assets <- readr::read_csv(cs_path(cfg, "normalized", "bea_fixed_assets_detail", "assets.csv.gz"),
                          col_types = readr::cols(.default = "c"), progress = FALSE)
assets$production_equipment <- as.logical(assets$production_equipment)
split_code <- function(x) do.call(rbind, strsplit(x, "|", fixed = TRUE))
to_long <- function(o) {
  p <- split_code(o$classification_code)
  data.frame(industry_code = p[, 1], asset_code = p[, 2], year = as.integer(o$period), value = o$value,
             stringsAsFactors = FALSE)
}
cur <- to_long(fa[fa$indicator_id == "bea_fa_detail.investment_current", ])
real <- to_long(fa[fa$indicator_id == "bea_fa_detail.investment_real" &
                     startsWith(fa$classification_code, paste0(AUTO_FA, "|")), ])
rm(fa); invisible(gc())
equip <- assets$asset_code[assets$asset_group == "equipment"]
sh <- cs_fa_detail_industry_share(cur, AUTO_FA, assets = equip)
sh <- merge(sh, assets[, c("asset_code", "asset_label", "production_equipment")], by = "asset_code", all.x = TRUE)
sh$autos_real_fixed_cost_2017 <- real$value[match(paste(sh$asset_code, sh$year), paste(real$asset_code, real$year))]
sh <- sh[order(!sh$production_equipment, sh$asset_code, sh$year),
         c("asset_code", "asset_label", "production_equipment", "year", "industry_value", "all_industry_sum", "share",
           "share_status", "industry_rank", "n_industries", "n_industries_reported", "autos_real_fixed_cost_2017")]
names(sh)[names(sh) == "industry_value"] <- "autos_336M_current"
names(sh)[names(sh) == "industry_rank"] <- "autos_rank_among_industries"
sh$unit_note <- "USD millions; share = autos (336M, NAICS 3361-3363) / sum of the 74 published industry cells; BEA detailed estimates, partly judgmental"
write_csv(sh, "J6a_fa_asset_shares.csv")

YRS <- c(1967L, 1977L, 1987L, 1997L, 2007L, 2017L, 2024L, 2025L)
focus <- c(CS_FA_DETAIL_PRODUCTION_ASSETS, "EQ00")
sm <- sh[sh$asset_code %in% focus & sh$year %in% YRS, ]
wide <- do.call(rbind, lapply(split(sm, sm$asset_code), function(x) {
  r <- data.frame(asset_code = x$asset_code[1], asset_label = x$asset_label[1], stringsAsFactors = FALSE)
  for (y in YRS) {
    z <- x[x$year == y, ]
    r[[paste0("share_", y)]] <- if (nrow(z)) z$share else NA_real_
    r[[paste0("autos_usd_m_", y)]] <- if (nrow(z)) z$autos_336M_current else NA_real_
    r[[paste0("rank_", y)]] <- if (nrow(z)) z$autos_rank_among_industries else NA_integer_
  }
  r
}))
recent <- sh[sh$asset_code %in% focus & sh$year %in% 2015:2024, ]
wide$mean_share_2015_2024 <- vapply(wide$asset_code, function(a) {
  z <- recent[recent$asset_code == a, ]
  if (nrow(z) == 10 && !any(is.na(z$share))) sum(z$autos_336M_current) / sum(z$all_industry_sum) else NA_real_ }, numeric(1))
wide <- wide[order(-wide$share_2024), ]
wide$note <- "share_<year> = autos / all-industry sum; mean_share_2015_2024 = summed autos / summed all-industry over 2015-2024; ranks among 74 industries (1 = largest buyer)"
write_csv(wide, "J6a_fa_asset_shares_summary.csv")

# ---- (b) 1997 capital flow table -------------------------------------------------------------------------------
say("reading 1997 capital flow table observations")
cf <- read_obs("bea_capital_flow_1997")
cf_vintage <- unique(cf$vintage)
com <- readr::read_csv(cs_path(cfg, "normalized", "bea_capital_flow_1997", "commodities.csv.gz"),
                       col_types = readr::cols(.default = "c", published_total = "d", row_sum = "d"), progress = FALSE)
fl <- cf[cf$indicator_id == "bea_cft97.investment_flow", ]
p <- split_code(fl$classification_code)
parsed <- list(cells = data.frame(commodity_code = p[, 1], industry_code = p[, 2], raw_value = NA_character_,
                                  value = fl$value, stringsAsFactors = FALSE),
               totals = as.data.frame(com, stringsAsFactors = FALSE))
cs <- cs_cft97_group_shares(parsed)
cs$autos_3361 <- parsed$cells$value[match(paste(cs$commodity_code, "3361"), paste(parsed$cells$commodity_code, parsed$cells$industry_code))]
cs$autos_336A <- parsed$cells$value[match(paste(cs$commodity_code, "336A"), paste(parsed$cells$commodity_code, parsed$cells$industry_code))]
cs$equipment_commodity <- grepl("^33[2-5]", cs$commodity_code)
cs <- cs[order(-cs$share, cs$commodity_code),
         c("commodity_code", "commodity_label", "equipment_commodity", "autos_3361", "autos_336A", "group_value",
           "published_total", "share", "share_status", "group_rank", "largest_other_industry", "largest_other_value")]
names(cs)[names(cs) == "group_value"] <- "autos_3361_336A"
names(cs)[names(cs) == "group_rank"] <- "autos_rank_vs_single_industries"
cs$unit_note <- "USD millions, 1997 producers' prices; share = (3361 + 336A) / published Total of 123 using industries; 1997 benchmark only"
write_csv(cs, "J6b_capflow_1997_commodity_shares.csv")

# ---- (c) ACES robotics ---------------------------------------------------------------------------------------
say("reading ACES robotics observations")
ac <- as.data.frame(read_obs("census_aces_robotics"))
ac_vintage <- unique(ac$vintage)
rob <- cs_aces_robotics_shares(ac)
# Manufacturing detail lines only: drop 31-33 and the durable / nondurable aggregates ('321, 327, 33' and
# '31, 322-326'), i.e. any line that lists a 2-digit code or a code range.
is_agg <- vapply(strsplit(ac$classification_code, ",\\s*"), function(p) any(nchar(p) <= 2 | grepl("-", p)), logical(1))
mfg_lines <- ac[grepl("^3[1-3]", ac$classification_code) & !is_agg, ]
rob$autos_rank_among_mfg_lines <- vapply(rob$year, function(y) {
  z <- mfg_lines[mfg_lines$period == y, ]; a <- z$value[z$classification_code == CS_ACES_AUTO_CODE]
  if (!length(a) || is.na(a)) NA_integer_ else as.integer(sum(z$value > a, na.rm = TRUE) + 1L) }, integer(1))
rob$n_mfg_lines <- vapply(rob$year, function(y) sum(mfg_lines$period == y), integer(1))
rob$n_mfg_lines_not_published <- vapply(rob$year, function(y) sum(mfg_lines$period == y & is.na(mfg_lines$value)), integer(1))
rob$largest_other_mfg_line <- vapply(rob$year, function(y) {
  z <- mfg_lines[mfg_lines$period == y & mfg_lines$classification_code != CS_ACES_AUTO_CODE & !is.na(mfg_lines$value), ]
  z <- z[order(-z$value), ][1, ]
  sprintf("%s (%s): %s", sub("^Industry line: ([^;]*).*$", "\\1", z$quality_note), z$classification_code, num(z$value)) },
  character(1))
rob$unit_note <- "USD millions, current; autos = ACES line '3361, 3362, 3363'; RSE in percent (Table 2b); ranks among published manufacturing detail lines (aggregates 31-33 and durable/nondurable goods excluded; suppressed lines not ranked)"
write_csv(rob, "J6c_aces_robotics.csv")

# ---- (d) intermediate (J1) vs capital purchases --------------------------------------------------------------
say("reading J1 lead-customer shares (read only)")
j1 <- utils::read.csv(file.path(J_DIR, "J1_lead_customer_share_2017.csv"), colClasses = c(code = "character"),
                      stringsAsFactors = FALSE)
CMP <- data.frame(
  io_2017 = c("333517", "333514", "333511"),
  item = c("Machine tools", "Special dies, tools, jigs and fixtures", "Industrial molds"),
  cft_1997 = c("333512+333513", "333514", "333511"), stringsAsFactors = FALSE)
cmp <- do.call(rbind, lapply(seq_len(nrow(CMP)), function(i) {
  r <- j1[j1$code == CMP$io_2017[i], ]
  codes <- strsplit(CMP$cft_1997[i], "+", fixed = TRUE)[[1]]
  b <- cs[cs$commodity_code %in% codes, ]
  ei30 <- function(y) sh$share[sh$asset_code == "EI30" & sh$year == y]
  data.frame(item = CMP$item[i], io_2017_code = CMP$io_2017[i],
             j1_mv_share_of_intermediate_2017 = r$mv_share_of_intermediate,
             j1_mv_share_of_intermediate_domestic_2017 = r$mv_share_of_intermediate_domestic,
             j1_intermediate_share_of_use_2017 = r$intermediate_share_of_use,
             j1_equipment_investment_share_of_use_2017 = r$equipment_investment_share_of_use,
             cft_1997_codes = CMP$cft_1997[i],
             cft_1997_autos_usd_m = sum(b$autos_3361_336A), cft_1997_total_usd_m = sum(b$published_total),
             cft_1997_autos_share_of_investment = sum(b$autos_3361_336A) / sum(b$published_total),
             fa_ei30_autos_share_1997 = ei30(1997L), fa_ei30_autos_share_2017 = ei30(2017L),
             fa_ei30_autos_share_2024 = ei30(2024L), stringsAsFactors = FALSE)
}))
cmp$note <- paste("J1 = share of the commodity's intermediate sales bought by motor vehicles (2017 Use table, all-origin and",
                  "domestic); CFT = autos' share of the commodity's investment purchases (1997, single benchmark; 2017 code 333517",
                  "combines 1997 codes 333512 metal cutting and 333513 metal forming); FA EI30 = autos' share of all-industry",
                  "investment in the whole metalworking-machinery asset type (machine tools, dies, molds and other metalworking",
                  "equipment together; the same value on every row). Different years, prices and coverage: read side by side, do not difference.")
write_csv(cmp, "J6d_intermediate_vs_capital.csv")

# ---- Charts --------------------------------------------------------------------------------------------------
PAL <- c(EI30 = "#257de0", EI40 = "#f47230", EI50 = "#00b894")
LAB <- c(EI30 = "Metalworking machinery", EI40 = "Special industrial machinery", EI50 = "General industrial equipment")
lp <- sh[sh$asset_code %in% names(PAL) & sh$year >= 1960, ]
ends <- lp[lp$year == max(lp$year), ]
g1 <- ggplot(lp, aes(year, share, colour = asset_code)) +
  geom_line(linewidth = 0.8, na.rm = TRUE) +
  geom_text(data = ends, aes(label = paste0(LAB[asset_code], " ", pct(share, 0))), hjust = 0, nudge_x = 1,
            size = 3.1, colour = "#191919", show.legend = FALSE) +
  geom_point(data = ends, size = 2.2, show.legend = FALSE) +
  scale_colour_manual(values = PAL, labels = LAB, name = NULL) +
  scale_y_continuous(labels = function(x) paste0(round(100 * x), "%"), limits = c(0, NA), expand = expansion(c(0, 0.05))) +
  scale_x_continuous(limits = c(1960, max(lp$year) + 28), breaks = seq(1960, 2020, 10)) +
  labs(title = "Motor vehicles and parts (336M): share of US private investment in each equipment asset type",
       subtitle = "Current dollars, share of the sum of 74 industries, 1960-2025",
       x = NULL, y = "Autos' share of all-industry investment",
       caption = paste("Source: BEA detailed Fixed Assets estimates (detailnonres_inv1.xlsx,", paste0("vintage ", fa_vintage, ")."),
                       "BEA does not publish these industry-by-asset details in its tables because their quality is lower\n",
                       "than the aggregates (partly judgmental or trend-based). Ownership basis: leased equipment is counted",
                       "under the lessor. Descriptive only.")) +
  theme_minimal(base_size = 10) +
  theme(legend.position = "none", panel.grid.minor = element_blank(),
        panel.grid.major.x = element_blank(), panel.grid.major.y = element_line(colour = "#eeeeee"),
        plot.title = element_text(face = "bold"), plot.caption = element_text(hjust = 0, colour = "#666666", size = 7.5))
ggsave(file.path(J_DIR, "J6a_fa_asset_shares.png"), g1, width = 10, height = 5.6, dpi = 150, bg = "white")
say("wrote J6a_fa_asset_shares.png")

bp <- cs[cs$equipment_commodity & !is.na(cs$share) & cs$published_total >= 500, ]
bp <- utils::head(bp[order(-bp$share), ], 15)
bp$lab <- factor(paste0(bp$commodity_label, " (", bp$commodity_code, ")"), levels = rev(paste0(bp$commodity_label, " (", bp$commodity_code, ")")))
g2 <- ggplot(bp, aes(share, lab)) +
  geom_col(fill = "#257de0", width = 0.7) +
  geom_text(aes(label = paste0(pct(share), "  of $", num(published_total), "m")), hjust = -0.05, size = 3, colour = "#191919") +
  scale_x_continuous(labels = function(x) paste0(round(100 * x), "%"), limits = c(0, max(bp$share) * 1.45),
                     expand = expansion(c(0, 0))) +
  labs(title = "1997: autos' share of each equipment commodity's investment purchases",
       subtitle = "Motor vehicles (3361) + bodies, trailers and parts (336A); the 15 largest shares among equipment commodities with at least $500m of purchases",
       x = "Share of the commodity's purchases by all 123 using industries", y = NULL,
       caption = paste("Source: BEA 1997 Capital Flow Table (flow1997.xls, 180x123Combined, producers' prices,", paste0("vintage ", cf_vintage, ")."),
                       "The last capital flow table BEA produced;\na single 1997 benchmark. Columns are the industry that bought or leased the capital. Descriptive only.")) +
  theme_minimal(base_size = 10) +
  theme(panel.grid.minor = element_blank(), panel.grid.major.y = element_blank(),
        panel.grid.major.x = element_line(colour = "#eeeeee"), plot.title = element_text(face = "bold"),
        plot.title.position = "plot", plot.caption.position = "plot",
        plot.caption = element_text(hjust = 0, colour = "#666666", size = 7.5))
ggsave(file.path(J_DIR, "J6b_capflow_1997.png"), g2, width = 10, height = 5.8, dpi = 150, bg = "white")
say("wrote J6b_capflow_1997.png")

# ---- README --------------------------------------------------------------------------------------------------
w <- function(a) wide[wide$asset_code == a, ]
row_a <- function(a) {
  x <- w(a)
  sprintf("| %s (%s) | %s | %s | %s | %s | %s | %s | %s |", x$asset_label, a, pct(x$share_1997), pct(x$share_2007),
          pct(x$share_2017), pct(x$share_2024), pct(x$share_2025), pct(x$mean_share_2015_2024),
          ifelse(is.na(x$rank_2024), "n/a", x$rank_2024))
}
e30 <- function(y, col) sh[[col]][sh$asset_code == "EI30" & sh$year == y]
top_cf <- utils::head(cs[cs$equipment_commodity & !is.na(cs$share), ], 8)
cf_lines <- sprintf("- %s (%s): %s (%s of %s million dollars); autos rank %s against single using industries.",
                    top_cf$commodity_label, top_cf$commodity_code, pct(top_cf$share), num(top_cf$autos_3361_336A),
                    num(top_cf$published_total), top_cf$autos_rank_vs_single_industries)
rob_lines <- sprintf("| %d | %s | %s | %s | %s | %s | %s |", rob$year, num(rob$autos),
                     formatC(rob$autos_rse, format = "f", digits = 1), num(rob$all_industries), pct(rob$share_of_all),
                     pct(rob$share_of_manufacturing), rob$autos_rank_among_mfg_lines)
cmp_lines <- sprintf("| %s | %s / %s | %s | %s | %s | %s |", cmp$item, pct(cmp$j1_mv_share_of_intermediate_2017),
                     pct(cmp$j1_mv_share_of_intermediate_domestic_2017), pct(cmp$j1_equipment_investment_share_of_use_2017),
                     pct(cmp$cft_1997_autos_share_of_investment), pct(cmp$fa_ei30_autos_share_1997), pct(cmp$fa_ei30_autos_share_2017))
eq_rank <- sh[sh$year == 2024 & !is.na(sh$autos_rank_among_industries) & sh$autos_rank_among_industries == 1, ]
s90 <- sh[sh$asset_code == "EI30" & sh$year >= 1990, ]
lo <- s90[which.min(s90$share), ]; hi <- s90[which.max(s90$share), ]
not1 <- s90$year[s90$autos_rank_among_industries != 1]
eq_all <- function(y) sh$all_industry_sum[sh$asset_code == "EQ00" & sh$year == y]
ei30_of_eq <- function(y) e30(y, "all_industry_sum") / eq_all(y)
sh_at <- function(a, y) sh$share[sh$asset_code == a & sh$year == y]
rank_at <- function(a, y) sh$autos_rank_among_industries[sh$asset_code == a & sh$year == y]
eqi <- range(cmp$j1_equipment_investment_share_of_use_2017, na.rm = TRUE)
eqi_txt <- sprintf("%s-%s", formatC(100 * eqi[1], format = "f", digits = 0), pct(eqi[2], 0))
cf_at <- function(k) cs$share[cs$commodity_code == k]
key_lines <- ac[ac$classification_code %in% c(CS_ACES_AUTO_CODE, "31-33", "all_industries"), ]
key_ok <- all(key_lines$status == "reported")
ratio <- cmp$cft_1997_autos_share_of_investment / cmp$j1_mv_share_of_intermediate_2017
mw <- cs[grepl("^3335", cs$commodity_code), ]

readme <- c(
  "# J6. Autos as a buyer of capital equipment",
  "",
  paste0("J1 measures how much of each supplier industry's *intermediate* sales the auto industry buys. Machine tools, dies, molds, welding equipment and robots are mostly sold as *capital equipment*: in the 2017 Use table ", eqi_txt, " of machine tools', dies' and molds' use is equipment investment, which the Use table does not attribute to a buying industry. J6 fills that gap with three published sources. It is descriptive: shares of a single published measure, no scores, no causal reading."),
  "",
  "| Part | Question | Source | Files |",
  "|---|---|---|---|",
  "| J6a | What share of US private investment in each equipment asset type is made by motor vehicles and parts (336M = NAICS 3361-3363)? | BEA detailed Fixed Assets, investment by industry and asset type, 1947-2025 | `J6a_fa_asset_shares.csv`, `J6a_fa_asset_shares_summary.csv`, `J6a_fa_asset_shares.png` |",
  "| J6b | In 1997, what share of each capital-goods commodity did autos buy? | BEA 1997 Capital Flow Table (the last one BEA produced) | `J6b_capflow_1997_commodity_shares.csv`, `J6b_capflow_1997.png` |",
  "| J6c | What share of robotic-equipment capital expenditure is made by autos? | Census ACES robotics Tables 2a/2b, 2019-2022 | `J6c_aces_robotics.csv` |",
  "| J6d | How do these compare with J1's intermediate lead-customer shares for machine tools, dies and molds? | J1 output (read only) + J6a + J6b | `J6d_intermediate_vs_capital.csv` |",
  "",
  "Script: `scripts/capability_space/diag_anchor_capex.R` (after `scripts/capability_space/fetch_capex.R`). Helpers: `R/capability_space/cs_capex.R`. Source fragments: `config/capability_space/sources/{bea_fixed_assets_detail,bea_capital_flow_1997,census_aces_robotics}.yml`.",
  "",
  "## J6a. Investment by asset type (BEA detailed Fixed Assets)",
  "",
  "**Method.**",
  "- Investment in private nonresidential fixed assets, current dollars, by 74 BEA industries x NIPA asset type (`detailnonres_inv1.xlsx`, Datasets sheet; fixed-cost 2017 dollars from `detailnonres_inv2.xlsx` are kept as `autos_real_fixed_cost_2017` for the autos row).",
  "- Share = autos' cell / the sum of the 74 published industry cells for that asset type and year (the file has no all-industry total). A share is NA, never imputed, if any cell is missing; none is missing in this vintage.",
  "- `autos_rank_among_industries`: 1 + the number of industries with a larger cell (ties count in autos' favour).",
  "- Production-equipment asset types: the NIPA industrial-equipment group (EI11-EI60) plus non-medical instruments (EP36). EI30 metalworking machinery covers machine tools, dies, molds, welding and other metalworking equipment in one asset type; it is the one closest to the auto industry's production capability.",
  "",
  sprintf("**Descriptive results (current dollars; vintage %s).** Autos' share of all-industry investment, and autos' rank among 74 industries in 2024:", fa_vintage),
  "",
  "| Asset type | 1997 | 2007 | 2017 | 2024 | 2025 | 2015-2024 | Rank 2024 |",
  "|---|---|---|---|---|---|---|---|",
  vapply(wide$asset_code, row_a, character(1)),
  "",
  sprintf("- Metalworking machinery (EI30): autos invested %s million dollars in 1997, %s in 2007, %s in 2017, %s in 2024 and %s in 2025 (current dollars), against an all-industry sum of %s, %s, %s, %s and %s.",
          num(e30(1997, "autos_336M_current")), num(e30(2007, "autos_336M_current")), num(e30(2017, "autos_336M_current")),
          num(e30(2024, "autos_336M_current")), num(e30(2025, "autos_336M_current")), num(e30(1997, "all_industry_sum")),
          num(e30(2007, "all_industry_sum")), num(e30(2017, "all_industry_sum")), num(e30(2024, "all_industry_sum")),
          num(e30(2025, "all_industry_sum"))),
  sprintf("- Equipment asset types where autos are the largest investing industry in 2024: %s.",
          if (nrow(eq_rank)) paste(sprintf("%s (%s, %s)", eq_rank$asset_label, eq_rank$asset_code, pct(eq_rank$share)), collapse = "; ") else "none"),
  sprintf("- EI30 since 1990: autos are the largest investing industry in every year except %s; the share ranges from %s (%d) to %s (%d), and is %s-%s in 2020-2025.",
          if (length(not1)) paste(not1, collapse = ", ") else "none", pct(lo$share), lo$year, pct(hi$share), hi$year,
          pct(min(s90$share[s90$year >= 2020])), pct(max(s90$share[s90$year >= 2020]))),
  sprintf("- Metalworking machinery is a small part of all private equipment investment (%s in 1997, %s in 2017, %s in 2024), so autos' share of total equipment investment (EQ00 row) is small.",
          pct(ei30_of_eq(1997)), pct(ei30_of_eq(2017)), pct(ei30_of_eq(2024))),
  sprintf("- Some rows show what the caveat below means: autos' rank %s in photocopy and related equipment (EP31) in 2024, non-medical instruments (EP36) at %s in 2007 against %s in 1997 and %s in 2017, and electric transmission equipment (EI60) at %s in 1997 and %s in 2017 are features of BEA's allocation of the detail, not evidence about auto plants.",
          rank_at("EP31", 2024), pct(sh_at("EP36", 2007)), pct(sh_at("EP36", 1997)), pct(sh_at("EP36", 2017)),
          pct(sh_at("EI60", 1997)), pct(sh_at("EI60", 2017))),
  "",
  "**Quality caveat (BEA readme, kept in every observation).** BEA does not publish these detailed industry-by-type estimates in its tables \"because their quality is significantly less than that of the higher level aggregates\"; they are \"more likely to be either based on judgmental trends, on trends in the higher level aggregate, or on less reliable source data\". Industry allocations are benchmarked to Census capital-expenditure surveys and to capital flow tables, the latest of which is 1997. Treat year-to-year movements in one cell with caution; levels and broad shifts over a decade are the defensible reading. Ownership basis: equipment leased from a lessor is counted under rental and leasing (5320), not under autos.",
  "",
  "## J6b. 1997 Capital Flow Table (single benchmark)",
  "",
  "**Method.** Sheet 180x123Combined: 180 I-O commodities x 123 using industries, millions of 1997 dollars, producers' prices, equipment, software and structures combined. Autos = 3361 (motor vehicle manufacturing) + 336A (motor vehicle body, trailer and parts manufacturing). Share = autos / the published Total (every Total equals its row sum). Each column is the industry that bought *or leased* the capital in 1997.",
  "",
  "**Descriptive results (1997), equipment commodities with the largest auto shares:**",
  cf_lines,
  "",
  paste0("Machine tools and tooling stand out: in 1997 autos bought ", pct(cf_at("333512")), " of metal-cutting machine tools and ", pct(cf_at("333514")), " of special dies, tools, jigs and fixtures. This table is the only industry-by-commodity capital flow table on a NAICS basis; BEA did not produce a 2002 or later one, so the shares cannot be updated and 1997 commodity codes (333512, 333513) differ from the 2017 I-O code (333517)."),
  "",
  "## J6c. Robotic equipment (Census ACES, 2019-2022)",
  "",
  "| Year | Autos ($m) | Autos RSE (%) | All industries ($m) | Autos' share of all | Autos' share of manufacturing | Autos' rank among published manufacturing lines |",
  "|---|---|---|---|---|---|---|",
  rob_lines,
  "",
  sprintf("- Largest other manufacturing line each year: %s.", paste(sprintf("%d %s", rob$year, rob$largest_other_mfg_line), collapse = "; ")),
  sprintf("- Autos' RSE by year: %s (percent). An RSE above 15%% gives quality_flag caution. Cells marked D (disclosure), S/X (not published) or Z (positive but under $0.5 million) are kept with distinct statuses and value NA in the observations; %s",
          paste(sprintf("%d %s", rob$year, formatC(rob$autos_rse, format = "f", digits = 1)), collapse = ", "),
          if (key_ok) "the autos, manufacturing and all-industry lines are published numbers in every year." else "at least one of the autos, manufacturing or all-industry lines is not published in some year (see J6c)."),
  "- Ranks are among the published manufacturing detail lines; the durable- and nondurable-goods aggregates and lines that are not published are not ranked.",
  "- Definitions: ACES asks companies for capital expenditure on robotic equipment as reported on the survey form; the autos line combines 3361-3363 (vehicles, bodies and trailers incl. RVs, parts) and cannot be split. Four years only; Census has not published robotics tables at the same path for 2023 or 2024.",
  "",
  "## J6d. Intermediate lead-customer shares (J1) vs capital purchases",
  "",
  "| Equipment | J1 2017: motor vehicles' share of intermediate sales (all-origin / domestic) | J1 2017: equipment investment share of total use | CFT 1997: autos' share of investment purchases | FA EI30 1997: autos' share | FA EI30 2017: autos' share |",
  "|---|---|---|---|---|---|",
  cmp_lines,
  "",
  sprintf("- Autos' share of *investment* purchases in 1997 is %s times their 2017 share of *intermediate* sales for machine tools, %s times for dies, tools, jigs and fixtures, and %s times for industrial molds (%s vs %s). The years differ (1997 vs 2017), so the ratios are rough contrasts, not a time comparison. Because %s of these commodities' use is equipment investment, an intermediate-only reading (J1) leaves most of autos' purchases of tooling out of view.",
          formatC(ratio[1], format = "f", digits = 1), formatC(ratio[2], format = "f", digits = 1),
          formatC(ratio[3], format = "f", digits = 0), pct(cmp$cft_1997_autos_share_of_investment[3]),
          pct(cmp$j1_mv_share_of_intermediate_2017[3]), eqi_txt),
  sprintf("- The FA EI30 column is the whole metalworking-machinery asset type (the same value in every row) and the only annual series. In 1997 it gives autos %s; the capital flow table gives autos %s of all metalworking-machinery commodities together (3335xx: %s of %s million dollars). The two 1997 figures differ in prices (BEA asset prices vs producers' prices) and in ownership vs use (leased equipment).",
          pct(e30(1997, "share")), pct(sum(mw$autos_3361_336A) / sum(mw$published_total)), num(sum(mw$autos_3361_336A)),
          num(sum(mw$published_total))),
  "- The columns differ in year (1997 vs 2017), prices (producers' prices vs BEA asset prices), basis (commodity output vs asset type) and coverage (intermediate vs investment): read them side by side; do not subtract or combine them.",
  "",
  "## Caveats",
  "- **Partly modelled BEA detail (J6a).** See the quality caveat above; the annual series is a BEA allocation, not a survey of auto plants.",
  "- **1997 vintage (J6b).** The commodity detail is a single 1997 benchmark; the auto industry's equipment mix may have changed since, and robotics, electronics and EV-specific equipment are not identified separately in 1997.",
  "- **ACES robotics definitions (J6c).** Company-reported robotic equipment, four years, wide RSEs for autos in 2021-2022.",
  "- **Autos are combined 3361-3363 in every source** (BEA 336M; CFT 3361 + 336A; ACES '3361, 3362, 3363'): vehicle assembly cannot be separated from parts, bodies, trailers and RVs.",
  "- **Ownership and leasing.** BEA Fixed Assets assign leased equipment to the lessor; the 1997 CFT assigns it to the lessee; ACES counts companies' own capital expenditure.",
  "- **Not measured here:** where the equipment was made (imported vs domestic machine tools and robots), equipment stocks, or any effect of auto investment on the equipment industries.",
  "",
  sprintf("Vintages: bea_fixed_assets_detail %s, bea_capital_flow_1997 %s, census_aces_robotics %s.",
          paste(fa_vintage, collapse = ", "), paste(cf_vintage, collapse = ", "), paste(ac_vintage, collapse = ", ")))
writeLines(readme, file.path(J_DIR, "README_J6.md"), useBytes = TRUE)
say("wrote README_J6.md")
