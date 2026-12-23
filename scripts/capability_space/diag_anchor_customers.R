# Industrial Capability Space diagnostics, Output J1 (anchor role): how much of each US detail commodity's
# intermediate sales the motor-vehicle industries buy (BEA detail Use table, 2017 benchmark, 2024
# comprehensive-update vintage), with aerospace, other transportation and machinery as comparators.
# Descriptive only. Pure helpers: R/capability_space/cs_anchor_customers.R.
#
# Usage (from the repo root):
#   Rscript scripts/capability_space/diag_anchor_customers.R
#
# Inputs:  outputs/capability_space/normalized/bea_io_detail/io_detail_use_before_redefinitions_pro.csv.gz
#          outputs/capability_space/normalized/bea_io_detail/io_detail_import_matrix_before_redefinitions.csv.gz
#          data/capability_space/concordances/bea_io_naics.csv
# Outputs: outputs/capability_space/diagnostics/J_anchor_role/J1_lead_customer_share_2017.csv,
#          J1_lead_customer_focus.png, README_J1.md

suppressPackageStartupMessages({
  library(data.table)
  library(ggplot2)
})

root <- local({
  fa <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  start <- if (length(fa)) dirname(normalizePath(sub("^--file=", "", fa[1]), mustWork = FALSE)) else getwd()
  d <- normalizePath(start, winslash = "/", mustWork = FALSE)
  while (dirname(d) != d && !file.exists(file.path(d, "scripts", "utils", "capability_space_io.R"))) d <- dirname(d)
  d
})
source(file.path(root, "scripts", "utils", "capability_space_io.R"))
cfg <- cs_config(cs_find_root(root))
# Source only the helpers this script needs (other workstreams add R/capability_space files concurrently).
source(file.path(cfg$root, "R", "capability_space", "cs_anchor_customers.R"))

say <- function(...) message("[diag_anchor_customers] ", ...)
YEAR <- 2017L
SRC <- "bea_io_detail"
CLASS <- "BEA I-O detail 2017 benchmark (2024 comprehensive-update vintage, xlsx), use before redefinitions, producers' prices"
io_file <- function(tab) cs_path(cfg, "normalized", SRC, paste0("io_detail_", tab, ".csv.gz"))
J_DIR <- cs_path(cfg, "diagnostics", "J_anchor_role")
dir.create(J_DIR, recursive = TRUE, showWarnings = FALSE)

# ---- Inputs -------------------------------------------------------------------------------------------------
say("reading 2017 Use and import matrices")
sel <- c("row_code", "col_code", "value", "year")
use <- fread(io_file("use_before_redefinitions_pro"), select = sel, colClasses = list(character = c("row_code", "col_code")))[year == YEAR]
imp <- fread(io_file("import_matrix_before_redefinitions"), select = sel, colClasses = list(character = c("row_code", "col_code")))[year == YEAR]
if (!nrow(use)) stop("No ", YEAR, " rows in the detail Use table")
conc <- fread(file.path(cfg$root, "data", "capability_space", "concordances", "bea_io_naics.csv"),
              select = c("bea_code", "label", "level", "summary_code"), colClasses = "character")

ind_cols <- unique(use$col_code[cs_anchor_customers_column_type(use$col_code) == "industry"])
groups <- cs_anchor_customers_buyer_groups(ind_cols, conc)
mv_codes <- groups$code[groups$group_id == "motor_vehicles"]
expected_mv <- ind_cols[grepl("^336(11[12]|120|2[0-9A-Z]{2}|3[0-9A-Z]{2})$", ind_cols)]
if (!setequal(mv_codes, expected_mv)) stop("Motor-vehicle buyer group does not match 336111/336112/336120/3362xx/3363xx")
say("motor-vehicle buyer codes: ", paste(sort(mv_codes), collapse = ", "))
say("buyer groups: ", length(unique(groups$group_id)), "; unmapped: ", sum(grepl("^unmapped:", groups$group_id)))

det_lab <- unique(conc[level == "detail", .(code = bea_code, label)])[!duplicated(code)]
row_codes <- unique(use$row_code[cs_anchor_customers_row_type(use$row_code) == "commodity"])
rows <- data.table(code = union(row_codes, det_lab$code))
rows[det_lab, label := i.label, on = "code"]
rows[is.na(label), label := code]

# ---- Shares (all origins) and the same on the domestic basis (use minus imports) ----------------------------
say("computing lead-customer shares for ", nrow(rows), " commodities")
tab <- as.data.table(cs_anchor_customers_shares(use, groups, rows))

dom <- merge(use[, .(row_code, col_code, value)], imp[, .(row_code, col_code, imp = value)],
             by = c("row_code", "col_code"), all.x = TRUE)
dom[, value := value - fifelse(is.na(imp), 0, imp)][, imp := NULL]
dtab <- as.data.table(cs_anchor_customers_shares(dom, groups, rows))
tab[dtab, `:=`(mv_share_of_intermediate_domestic = i.mv_share_of_intermediate,
               mv_share_domestic_status = i.mv_share_status,
               mv_rank_among_buyer_groups_domestic = i.mv_rank_among_buyer_groups,
               mv_is_largest_buyer_group_domestic = i.mv_is_largest_buyer_group), on = "code"]
tab[, mv_share_domestic_minus_all_origin := mv_share_of_intermediate_domestic - mv_share_of_intermediate]
dq <- tab[!is.na(mv_share_domestic_minus_all_origin), abs(mv_share_domestic_minus_all_origin)]
dd <- max(dq); n_dd5 <- sum(dq > 0.05); n_dd0 <- sum(dq < 1e-9)
say("domestic vs all-origin motor-vehicle share: max |diff| ", signif(dd, 3), "; identical ", n_dd0, " of ",
    length(dq), "; > 5 points ", n_dd5)
t001_gap <- tab[!is.na(published_total_intermediate_t001) & in_use_table,
                max(abs(total_intermediate_sales - published_total_intermediate_t001))]
say("max |sum of industry cells - published T001| ($ million): ", t001_gap)

focus <- as.data.table(cs_anchor_customers_focus())
tab[, is_motor_vehicle_code := code %in% mv_codes]
tab[focus, `:=`(focus_group = i.focus_group, focus_label = i.short_label), on = "code"]
tab[, `:=`(source_id = SRC, classification = CLASS, year = YEAR,
           indicator_id = "use_before_redefinitions_pro (industry columns = intermediate sales)",
           unit_note = "Values in millions of USD; shares are fractions")]
setcolorder(tab, c("source_id", "classification", "year", "indicator_id", "code", "label", "focus_group", "focus_label",
                   "is_motor_vehicle_code"))
setorder(tab, -mv_share_of_intermediate, na.last = TRUE)
fwrite(tab, file.path(J_DIR, "J1_lead_customer_share_2017.csv"))
say("wrote J1_lead_customer_share_2017.csv (", nrow(tab), " rows)")

# ---- Chart: focus commodities ------------------------------------------------------------------------------
cd <- as.data.table(cs_anchor_customers_chart_data(tab, focus))
fx <- tab[!is.na(focus_group)]
fx[, ylab := paste0(focus_label, " (", code, ")",
                    fifelse(share_basis_status != "ok", "",
                    fifelse(mv_is_largest_buyer_group %in% TRUE, "  *", "")))]
fx[, ord := fifelse(is.na(mv_share_of_intermediate), -1, mv_share_of_intermediate)]
cd[fx, `:=`(ylab = i.ylab, ord = i.ord), on = "code"]
cd[, ylab := factor(ylab, levels = unique(fx[order(ord)]$ylab))]
cd[, focus_group := factor(focus_group, levels = unique(focus$focus_group))]
cd[, panel := factor(panel, levels = c("buyers", "uses"),
                     labels = c("Share of intermediate sales bought by...", "Where total use goes (excl. imports)"))]
PAL <- c(motor_vehicles = "#f47230", aerospace = "#257de0", other_transportation = "#00b894", machinery = "#6a4ce2",
         intermediate = "#7f7f7f", equipment_investment = "#f2a600", exports = "#9fc5e8", other_final_uses = "#d9d9d9")
LAB <- c(motor_vehicles = "Motor vehicles & parts (3361-3363)", aerospace = "Aerospace (3364)",
         other_transportation = "Other transport equip. (3365-3369)", machinery = "Machinery (333)",
         intermediate = "Intermediate use (all industries)", equipment_investment = "Equipment investment (buyer not identified)",
         exports = "Exports", other_final_uses = "Other final uses")
cd[, series := factor(series, levels = names(LAB))]
b <- cd[panel == levels(panel)[1] & !is.na(value)]
dmv <- unique(b[series == "motor_vehicles", .(code, ylab, focus_group, panel)])
dmv[tab, value := i.mv_share_of_intermediate_domestic, on = "code"]
dmv <- dmv[!is.na(value)]
u <- cd[panel == levels(panel)[2] & !is.na(value)]
# Focus rows with no computable share stay on the axis with a text marker (never plotted as 0).
miss <- unique(cd[is.na(value) & series == "motor_vehicles", .(ylab, focus_group, panel, value = 0,
                                                               txt = "no commodity row in the 2017 Use table")])
p <- ggplot() +
  geom_col(data = u, aes(x = value, y = ylab, fill = series), width = 0.7, position = position_stack(reverse = TRUE)) +
  geom_text(data = miss, aes(x = value, y = ylab, label = txt), hjust = 0, size = 2.6, colour = "#666666", fontface = "italic") +
  geom_point(data = b[series != "motor_vehicles"], aes(x = value, y = ylab, colour = series), size = 1.8, alpha = 0.9) +
  geom_point(data = b[series == "motor_vehicles"], aes(x = value, y = ylab, colour = series), size = 3) +
  geom_point(data = dmv, aes(x = value, y = ylab), shape = 21, colour = "#f47230", fill = NA, size = 3, stroke = 0.9) +
  facet_grid(focus_group ~ panel, scales = "free", space = "free_y", labeller = label_wrap_gen(22)) +
  scale_colour_manual(values = PAL, labels = LAB, name = NULL, drop = TRUE) +
  scale_fill_manual(values = PAL, labels = LAB, name = NULL, drop = TRUE) +
  scale_x_continuous(labels = function(x) paste0(round(100 * x), "%")) +
  labs(x = NULL, y = NULL,
       title = "US motor-vehicle industries as a buyer of supplier commodities, 2017",
       subtitle = paste("Left: share of each commodity's intermediate sales (all origins) bought by each industry group;",
                        "hollow orange circle = motor-vehicle share on the domestic basis\n(Use minus BEA import matrix).",
                        "Right: split of the commodity's total use (excluding imports).",
                        paste0("* motor vehicles are the largest of ", length(unique(groups$group_id)), " buying groups"),
                        "\n(BEA summary industries, with 3364 split into aerospace and other transport)."),
       caption = paste("Source: BEA detail Use table before redefinitions, 2017 benchmark (2024 comprehensive-update vintage).",
                       "Intermediate sales exclude capital purchases: machine tools, robots, dies and molds bought as",
                       "\nfixed investment sit in equipment investment, which BEA does not allocate to buying industries.",
                       "Shares are descriptive transactions, not capability or dependence measures.")) +
  theme_minimal(base_size = 10) +
  theme(panel.grid.minor = element_blank(), panel.grid.major.y = element_line(colour = "#eeeeee"),
        plot.title = element_text(face = "bold"), plot.caption = element_text(hjust = 0, colour = "#666666", size = 7.5),
        legend.position = "bottom", strip.text = element_text(face = "bold"), strip.text.y = element_text(angle = 0),
        axis.text.y = element_text(size = 8)) +
  guides(colour = guide_legend(nrow = 2, order = 1), fill = guide_legend(nrow = 2, order = 2))
ggsave(file.path(J_DIR, "J1_lead_customer_focus.png"), p, width = 13, height = 12, dpi = 150, bg = "white")
say("wrote J1_lead_customer_focus.png")

# ---- README_J1.md ------------------------------------------------------------------------------------------
pct <- function(x) ifelse(is.na(x), "n/a", ifelse(x == 0, "0%", ifelse(abs(x) < 0.01, sprintf("%.1f%%", 100 * x), sprintf("%.0f%%", 100 * x))))
musd <- function(x) format(round(x), big.mark = ",", trim = TRUE)
nonmv <- tab[is_motor_vehicle_code == FALSE & share_basis_status == "ok"]
n_lead <- nonmv[mv_is_largest_buyer_group %in% TRUE, .N]
n_lead_other <- nonmv[mv_rank_excl_own_group %in% 1L, .N]
lead_list <- nonmv[mv_is_largest_buyer_group %in% TRUE][order(-mv_share_of_intermediate)]
fline <- function(c) { r <- tab[code == c]
  if (!nrow(r) || r$share_basis_status != "ok") return(sprintf("%s (%s): not in the 2017 Use table", r$focus_label, c))
  sprintf("%s (%s): %s of $%s million intermediate sales went to motor vehicles (%s on the domestic basis; rank %s of %d buying groups%s); intermediate use is %s of total use, equipment investment %s",
          r$focus_label, c, pct(r$mv_share_of_intermediate), musd(r$total_intermediate_sales), pct(r$mv_share_of_intermediate_domestic), ifelse(is.na(r$mv_rank_among_buyer_groups), "-", r$mv_rank_among_buyer_groups),
          r$n_buying_groups, ifelse(r$mv_is_largest_buyer_group %in% TRUE, ", largest", ""),
          pct(r$intermediate_share_of_use), pct(r$equipment_investment_share_of_use)) }
grp_lines <- function(g) paste0("  - ", vapply(focus[focus_group == g, code], fline, character(1)), collapse = "\n")

readme <- c(
  "# J1. Motor vehicles as lead customer of US supplier industries (BEA detail Use table, 2017)",
  "",
  "**What is shown.**",
  "- `J1_lead_customer_share_2017.csv`: for every detail commodity in the 2017 Use table (plus detail codes with no published row, kept with status `missing`), the share of its intermediate sales bought by motor-vehicle industries (336111, 336112, 336120, 3362xx, 3363xx = BEA summary 3361MV).",
  "- The same share for three comparators: aerospace (3364xx), other transportation equipment (3365xx, 3366xx, 3369xx) and machinery (BEA summary 333).",
  sprintf("- Whether motor vehicles are the largest buying industry group and their rank among %d buyer groups (BEA summary industries, with 3364OT split into aerospace and other transportation). `largest_other_buyer_group` and `mv_rank_excl_own_group` repeat this with the commodity's own industry group left out, because many commodities' largest buyer is their own industry.", length(unique(groups$group_id))),
  "- The single largest detail buying industry, and the split of the commodity's total use (excluding imports) into intermediate use, equipment investment, exports and other final uses.",
  "- `J1_lead_customer_focus.png`: focus commodities in production equipment, tooling and controls; materials; electronics and electrical.",
  "",
  "**Method.**",
  "- Intermediate sales = the sum of all industry columns of the commodity row (the published T001 basis). Shares are row sums by buyer group over that total. Values are all-origin (domestic plus imported) at producers' prices, before redefinitions.",
  sprintf("- `mv_share_of_intermediate_domestic` (and the domestic rank / largest-group flags) repeat the calculation on the domestic basis: Use minus BEA's import matrix, i.e. sales of US-produced output. The import matrix is BEA's estimate, built largely on import proportionality (the same import share for every buyer of a commodity), so the two shares are identical for %d of %d commodities with computable shares. For %d commodities they differ by more than 5 percentage points (largest %s points; `mv_share_domestic_minus_all_origin`), where BEA's import allocation departs from proportionality or small cells are rounded. The all-origin share is the headline; the domestic share is the closer reading of a US supplier's sales but rests on BEA's import allocation.", n_dd0, length(dq), n_dd5, round(100 * dd)),
  sprintf("- The largest difference between the summed industry cells and BEA's published T001 total is $%s million, consistent with cells being rounded to whole millions; `published_total_intermediate_t001` is kept for reference.", format(t001_gap)),
  "- Statuses are kept separate (`share_basis_status` for the row, `*_share_status` per buyer group): `reported` (non-zero purchases), `zero` (explicit 0 or blank cell; BEA publishes millions of dollars, so blank includes amounts that round to zero), `missing` (commodity row not published, e.g. 331314 secondary aluminum, which appears in the 2017 Use table as a buying industry column but has no commodity row), `not_available` (a flagged non-numeric cell; none in 2017), `not_applicable` (no positive intermediate sales, e.g. structures, government output). Nothing is imputed.",
  "- For commodities made by a comparator group itself (e.g. 3363xx parts, 333xxx machinery), that group's share includes intra-group sales; the `note` column says so.",
  "- Commodity rows are products, not establishments: secondary products made by other industries are included in a row.",
  "",
  "**Descriptive results (2017).**",
  sprintf("- Motor vehicles are the largest buying group for %d of %d non-motor-vehicle commodities with computable shares, and the largest buyer outside the commodity's own industry group for %d.", n_lead, nrow(nonmv), n_lead_other),
  if (nrow(lead_list)) paste0("- Commodities where motor vehicles are the largest buying group: ",
    paste(sprintf("%s (%s: %s of $%s million; domestic basis %s)", lead_list$label, lead_list$code, pct(lead_list$mv_share_of_intermediate),
                musd(lead_list$total_intermediate_sales), pct(lead_list$mv_share_of_intermediate_domestic)), collapse = "; "), ".") else NULL,
  "- Some of these rows have small intermediate totals or are dominated by final demand (for example computers and audio/video equipment); read each share with its dollar base and its use split.",
  "- Production equipment, tooling and controls:", grp_lines("Production equipment, tooling and controls"),
  "- Materials:", grp_lines("Materials"),
  "- Electronics and electrical:", grp_lines("Electronics and electrical"),
  "",
  "**What the 2017 data can and cannot show about capital equipment.**",
  "- The industry columns of the Use table record intermediate purchases (inputs used up in production). They do not record purchases of fixed assets.",
  "- Machine tools, industrial robots, presses, molds and dies bought as fixed assets appear in the final-demand equipment-investment columns (private F02E00; federal and state-local F06E00, F07E00, F10E00). The table records how much of each commodity went to equipment investment, but not which industry bought it.",
  "- So for capital-goods commodities the motor-vehicle share of intermediate sales covers only the intermediate slice of their use; the right panel of the chart and `equipment_investment_share_of_use` show how large the unallocated investment slice is. This diagnostic does not estimate how much of that investment the motor-vehicle industries made, and the share of intermediate sales should not be read as their share of total demand for these goods.",
  "- Evidence on capital purchases by buying industry would need a capital-flow table or industry investment-by-asset data, which are not in the module's inputs.",
  "",
  "**What this does not show.**",
  "- Transactions, not capabilities, know-how or spillovers: a high share says the motor-vehicle industries are a large customer, not that the supplier's capabilities depend on them or would be lost without them.",
  "- Direct sales only: indirect demand (e.g. steel sold to a stamping plant that sells to an assembler) and the replacement-parts market (sold through wholesale and retail, and to households) are not attributed to motor vehicles. See F4 (share of commodity output) and F5 (total requirements) for related views.",
  "- One benchmark year (2017). It says nothing about the EV transition after 2017, and shares can move with the cycle.",
  "- Commodity-level averages: a share can hide plants or product lines that sell almost entirely to automakers, or almost not at all.",
  "",
  "**Files.** `J1_lead_customer_share_2017.csv`, `J1_lead_customer_focus.png`. Code: `scripts/capability_space/diag_anchor_customers.R`, `R/capability_space/cs_anchor_customers.R`."
)
writeLines(readme, file.path(J_DIR, "README_J1.md"), useBytes = TRUE)
say("wrote README_J1.md")
