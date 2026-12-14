# Figure 10 (exploratory): complementary allied industrial capabilities, lithium-ion batteries.
# Run from the worktree root:  YF_SKIP_PDF=1 Rscript charts/yards_fences/scripts/10_allied_capabilities.R
source(file.path(Sys.getenv("YF_DIR", "charts/yards_fences"), "scripts", "lib_render.R"))
source(yf_path("R", "fig10_allied_capabilities.R"))
# OSI's own coercive-supplier rule (pure; R/strategic_position/supply_structure.R needs the stage vocabulary).
source(file.path(REPO_ROOT, "R", "utils", "supply_chain_stages.R"))
source(file.path(REPO_ROOT, "R", "strategic_position", "supply_structure.R"))
suppressPackageStartupMessages(library(dplyr))
yf_figure("fig10")

# ---- Inputs ---------------------------------------------------------------------------------------------------------
# Primary: the AIB run behind the canonical posture (2024 trade, 64-economy trusted network). Cross-check: the
# Explorer's current-trade run.
inp <- yf_rds("posture_outputs", "aib", "aib_inputs.rds")
res_meta <- yf_rds("posture_outputs", "aib", "aib_results.rds")$meta
classif <- yf_csv("posture_outputs", "aib", "aib_node_classification.csv")
inp_x <- yf_rds("aib_current", "aib_inputs.rds")
classif_x <- yf_csv("aib_current", "aib_node_classification.csv")
geo <- yf_rds("processed", "geo_alignment_tbl.rds")
coal <- yf_rds("processed", "coalition_tbl.rds")
cmfdi <- as.data.frame(yf_rds("processed", "cm_fdi_projects_tbl.rds"))
strat_cfg <- yaml::read_yaml(yf_in("repo", "config", "aib_strategic_layer.yml"))
sp <- as.data.frame(yf_rds("posture_outputs", "strategic_position_tbl.rds"))
gcim_path <- yf_in("raw", "GCIM_Investment_Capacity_aggregated.xlsx")
tmp <- tempfile(fileext = ".xlsx"); file.copy(gcim_path, tmp)
gcim_raw <- as.data.frame(readxl::read_excel(tmp, sheet = "mfg_ind_capacity", skip = 9))

# ---- Supplier groups (US perspective) --------------------------------------------------------------------------------
trusted <- sort(unique(res_meta$demand_iso))
trusted_cfg <- sort(unique(c(coal$iso3[coal$tier %in% c("core", "partner")], strat_cfg$allied$treat_as_allied)))
stopifnot(length(trusted) == 64, identical(trusted, trusted_cfg), "USA" %in% trusted)
pairs <- sp_coercive_pairs(geo)
coercive_us <- pairs$partner_iso[pairs$reporter_iso == "USA" & pairs$coercive %in% TRUE]
overlap <- sort(intersect(setdiff(trusted, "USA"), coercive_us))    # trusted network members the bloc rule calls coercive
group_of <- function(iso3) fig10_groups(iso3, trusted, coercive_us)
message("Trusted members the OSI bloc rule counts as potentially coercive to the US: ", paste(overlap, collapse = ", "))

# ---- Chart A data ------------------------------------------------------------------------------------------------------
em <- as.data.frame(inp$exporter_metrics); prod <- as.data.frame(inp$production)
shares <- fig10_node_shares(em, prod)
stopifnot(all(FIG10_NODES$node_id %in% shares$node_id))
gap <- classif[, c("node_id", "residual_gap", "node_classification", "data_quality", "shock_exposure")]
flag <- intersect(overlap, unique(shares$iso3[shares$share >= 0.10]))
# The six-stage label of every node must match the AIB run.
stopifnot(identical(classif$supply_chain[match(FIG10_NODES$node_id, classif$node_id)], FIG10_NODES$step))
# OSI strategic choice for the US, Batteries technology x stage (canonical posture run).
us_choice <- sp[sp$iso3 == "USA" & sp$tech == "Batteries", c("supply_chain", "strategic_choice", "yard")]
da <- fig10a_data(shares, group_of, gap, flag = flag, choice = us_choice)
# QC: group rows sum to 1 for every node; country rows equal the source listing.
chk <- tapply(da$share[da$block == "groups"], da$node_id[da$block == "groups"], sum)
stopifnot(all(abs(chk - 1) < 1e-6))
qc_c <- da[da$block == "economies" & da$listed, ]
src_val <- shares$share[match(paste(qc_c$iso3, qc_c$node_id), paste(shares$iso3, shares$node_id))]
stopifnot(isTRUE(all.equal(qc_c$share, src_val)))

# Cross-check against the Explorer's current-trade run (exports-basis nodes and the gap).
shares_x <- fig10_node_shares(as.data.frame(inp_x$exporter_metrics), as.data.frame(inp_x$production))
xc <- merge(shares[, c("node_id", "iso3", "share", "basis")], shares_x[, c("node_id", "iso3", "share")], by = c("node_id", "iso3"),
            suffixes = c("_posture", "_explorer"), all = TRUE)
xc_gap <- merge(gap[, c("node_id", "residual_gap", "node_classification")],
                classif_x[, c("node_id", "residual_gap", "node_classification")], by = "node_id", suffixes = c("_posture", "_explorer"))
xc_gap <- xc_gap[xc_gap$node_id %in% FIG10_NODES$node_id, ]

# Six-stage OSI competitive position of the US in Batteries (a different layer: percentile among 219 economies).
us_cp <- sp[sp$iso3 == "USA" & sp$tech == "Batteries", c("supply_chain", "competitive_position_score", "competitive_position_percentile",
                                                       "home_share", "coercive_world_share", "trusted_world_share", "world_top_iso3",
                                                       "world_top_share", "strategic_choice", "yard")]

# ---- Chart B data --------------------------------------------------------------------------------------------------------
names(gcim_raw) <- tolower(names(gcim_raw))
gc <- gcim_raw[gcim_raw$technology == "Batteries" & gcim_raw$product == "Cells", ]
gcim_iso <- function(x) suppressWarnings(countrycode::countrycode(x, "country.name", "iso3c", warn = FALSE,
  custom_match = c(US = "USA", UK = "GBR", "Taiwan, Province of China" = "TWN", "Viet Nam" = "VNM", "South Korea" = "KOR")))
gc$iso3 <- gcim_iso(gc$country)
stopifnot(!anyNA(gc$iso3))
gc$value <- suppressWarnings(as.numeric(gc$value))
gc <- gc[!is.na(gc$value), ]
cells <- fig10b_gcim(gc, group_of)
# QC: GCIM operating cell capacity shares equal the AIB run's production listing for Li-ion cells.
op <- tapply(gc$value[gc$category == "Current operational capacity"], gc$iso3[gc$category == "Current operational capacity"], sum)
op_sh <- op / sum(op)
p_cells <- prod[prod$node_id == "li-ion-cells-and-packs", ]
stopifnot(max(abs(op_sh[p_cells$iso3] - p_cells$production_share)) < 1e-6)

fdi_us <- cmfdi[cmfdi$destination_iso3 == "USA" & cmfdi$tech == "Batteries" & cmfdi$index_use %in% TRUE, ]
fdi <- fig10b_fdi(fdi_us, group_of, top = 5)
stopifnot(abs(sum(fdi$usd_bn) - sum(fdi_us$capital_usd_m[fdi_us$status %in% c("Completed", "Operational", "Under Construction", "Announced")] *
                                      fdi_us$attribution_weight[fdi_us$status %in% c("Completed", "Operational", "Under Construction", "Announced")], na.rm = TRUE) / 1000) < 1e-9)

# ---- Numbers for headline / notes -----------------------------------------------------------------------------------------
gv <- function(row, node) da$share[da$iso3 == row & da$node_id == node & da$block != "economies"]
cv <- function(iso, node) da$share[da$iso3 == iso & da$node_id == node & da$block == "economies"]
num <- list(
  tr = setNames(sapply(FIG10_NODES$node_id, function(n) gv("trusted_all", n)), FIG10_NODES$node_id),
  cn = setNames(sapply(FIG10_NODES$node_id, function(n) gv("CHN", n)), FIG10_NODES$node_id),
  gap = setNames(sapply(FIG10_NODES$node_id, function(n) gv("gap", n)), FIG10_NODES$node_id))
print(round(100 * do.call(rbind, num), 1))
cells_tot <- tapply(cells$value, list(cells$group, cells$status), sum)
print(round(cells_tot))
fdi_tot <- tapply(fdi$usd_bn, list(fdi$label, fdi$status2), sum); print(round(fdi_tot, 2))
print(us_cp)
print(xc_gap)


# ---- Headline numbers (all from the plotted tables) -----------------------------------------------------------------------
pc <- function(x) sprintf("%.0f%%", 100 * x)
n_li_ore_tr <- num$tr[["lithium-minerals"]]; n_co_ore_tr <- num$tr[["cobalt-ores"]]
n_li_chem_cn <- num$cn[["lithium-chemicals"]]; n_co_chem_cn <- num$cn[["cobalt-intermediates-and-chemicals"]]
n_cells_cn <- num$cn[["li-ion-cells-and-packs"]]
stopifnot(n_li_ore_tr > 0.5, n_co_ore_tr > 0.5, n_li_chem_cn > 0.5, n_co_chem_cn > 0.5)
allied <- c("USA", "trusted")
cap_cn_all <- sum(cells$value[cells$group == "CHN"]); cap_al_all <- sum(cells$value[cells$group %in% allied])
cap_cn_op <- sum(cells$value[cells$group == "CHN" & cells$status == "operating"])
cap_al_op <- sum(cells$value[cells$group %in% allied & cells$status == "operating"])
ratio_all <- cap_cn_all / cap_al_all; ratio_op <- cap_cn_op / cap_al_op
fdi_by <- tapply(fdi$usd_bn, fdi$label, sum); fdi_total <- sum(fdi$usd_bn)
jk_share <- sum(fdi_by[c("Japan", "Korea")]) / fdi_total
fdi_built_share <- sum(fdi$usd_bn[fdi$status2 == "built"]) / fdi_total
gcim_trusted_n <- length(unique(gc$iso3[group_of(gc$iso3) == "trusted" & gc$value > 0 &
                                         gc$category %in% c("Current operational capacity", "Operational yet to come online",
                                                            "Under construction - anticipated capacity", "Announced - anticipated capacity")]))
fdi_undisclosed <- sum(is.na(fdi_us$capital_usd_m) & fdi_us$status %in% c("Completed", "Operational", "Under Construction", "Announced"))
message(sprintf("Cells: China/allied all-status %.2f, operating %.2f; FDI total %.1fbn, JPN+KOR %.2f, built %.2f; GCIM trusted economies %d; undisclosed %d",
                ratio_all, ratio_op, fdi_total, jk_share, fdi_built_share, gcim_trusted_n, fdi_undisclosed))

# ---- Render ----------------------------------------------------------------------------------------------------------------
vintage <- paste0("AIB inputs of the canonical posture run (supply-depth rebuild, main c1bbb369, 2026-12-05): 2024 Comtrade trade, ",
                  "IEA critical-minerals 2025 mine and refinery output, CIM Global 2026 release (Q4 2025 data) operating cell capacity; ",
                  "64-economy trusted network; OSI strategic choices of the same run; CIM Global capacity pipeline to 2030; ",
                  "CM-FDI project table of the same run")
src_a <- paste0("Source: NEIS Center analysis (OSI Allied Industrial Base model and strategic position) of UN Comtrade, IEA ",
                 "critical-minerals and Rhodium Group/MIT CEEPR Clean Investment Monitor data.")
src_b <- paste0("Source: NEIS Center analysis of Rhodium Group/MIT CEEPR Clean Investment Monitor (Global, 2026 release) ",
                "and the OSI critical-minerals FDI project table (company announcements).")
status <- "Exploratory or follow-up research"
placement <- "Medium-yard section (partner, not duplicate) or a box on the allied industrial base"

hl_a <- sprintf("Trusted partners mine most battery lithium and cobalt, but China refines most of both and holds %s of cell capacity",
                pc(n_cells_cn))
sub_a <- paste0("Share of world supply by battery-chain node (%), latest year: the US, trusted partners with 10% or more of a node, ",
                "and supplier groups; OSI's strategic choice for the US at each stage")
note_a <- paste0(
  "Note: One measure per column (bottom row): IEA 2025 mine or refinery output; 2025 operating cell capacity (CIM); or 2024 world ",
  "export share where no output data exist (cathode exports understate China's plant share). n/l = not in the IEA listing ",
  "(at most the 'not attributed' share), not zero. Trusted network = the 64 economies of the AIB coalition, incl. the US; ",
  "potentially coercive = OSI rule (Russia and the China-leaning UN-voting bloc), China shown separately; non-aligned is neither. ",
  "‡ Trusted-network member that the OSI bloc rule would class as potentially coercive. Gap = share of the network's 2024 imports ",
  "of the node not restored by re-routing all other existing trade if China's exports stop (AIB headline scenario; n/a = too ",
  "little data). Top row: OSI's choice for the US in the Batteries technology x stage cell (Secure = small yard, others ",
  "medium yard), a different layer from the AIB nodes. Snapshot of existing supply, not a capacity forecast.")

caveats_a <- c(
  "Mixed measures: physical output (IEA mine/refinery 2025), operating capacity (CIM 2025) and 2024 world export share; each column reads one measure so groups add up, but columns are not comparable with each other.",
  "Cathode materials, foil/electrolyte and separators are export shares: trade understates China where its output is consumed at home (most cathode capacity is in China).",
  "IEA listings name the main producers only: n/l is unknown (bounded by 'not attributed'), not zero.",
  sprintf("Indonesia supplies %s of world nickel intermediates and is in the trusted network but would be potentially coercive under OSI's bloc rule; the trusted-network nickel share depends on that classification.", pc(cv("IDN", "nickel-intermediates-and-chemicals"))),
  sprintf("DR Congo (%s of cobalt ore) is in the 64-economy trusted network, while China holds %s of cobalt refining.",
          pc(cv("COD", "cobalt-ores")), pc(n_co_chem_cn)),
  "The gap row is a trade re-routing scenario on 2024 trade (no new capacity), not a forecast.",
  "The OSI choice row is the technology x stage strategic-choice layer (basket codes); the heatmap columns are AIB dictionary nodes. They are not interchangeable.")
fin_a <- sprintf(paste0("Trusted partners hold %s of lithium ore and %s of cobalt ore, but China refines %s of lithium chemicals and %s of ",
                        "cobalt chemicals, makes %s of anode graphite and holds %s of operating cell capacity. The US itself holds 6%% or less of every node; ",
                        "Korea, Japan, Taiwan and Malaysia hold the network's mid-chain strengths (cathode, foil and separator exports). ",
                        "Re-routing existing trade leaves 51-62%% gaps in natural and anode graphite, lithium chemicals and cells if China's exports stop."),
                 pc(n_li_ore_tr), pc(n_co_ore_tr), pc(n_li_chem_cn), pc(n_co_chem_cn), pc(num$cn[["synthetic-graphite-anode-grade"]]), pc(n_cells_cn))

yf_render("fig10a_battery_allied_capabilities", "fig10",
  build = function() yf_panels(list(list(plot = fig10a_key(family = FAM), h = 0.42),
                                    list(plot = fig10a_plot(da, family = FAM), h = 4.75))),
  body_h = 5.2, title = hl_a, subtitle = sub_a, notes = note_a, source = src_a,
  data = da[, c("block", "row", "iso3", "group", "step", "node_id", "basis", "share", "label", "listed", "unlisted_max",
                "aib_class", "aib_data_quality", "choice", "yard")],
  meta = list(headline = hl_a, caption = sub_a, finding = fin_a, caveats = caveats_a, vintage = vintage,
              status = status, placement = placement, version = "A"))

# Chart B: what is being built.
hl_b <- sprintf("Allied firms are building US cell plants, but China's cell capacity, built and planned, is %.1f times the allied total",
                ratio_all)
sub_b <- paste0("Li-ion cell manufacturing capacity by status (2025 operating; pipeline to 2030) for China, the US and its trusted ",
                "partners (the allied total), and the foreign capital behind US battery plants")
note_b <- paste0(
  sprintf("Note: Capacity covers the %d trusted partners, the US and China in which CIM tracks cell plants; CIM lists no plants in ", gcim_trusted_n),
  "other potentially coercive or non-aligned economies, a coverage limit rather than a measured zero. Paused capacity excluded. ",
  "Announced capacity (hollow) is not built and may not be. Capital = disclosed project capital x the foreign parent's ",
  sprintf("ownership share (joint ventures with US partners count only the foreign share); %d projects without disclosed capital ", fdi_undisclosed),
  "are not counted. Built = completed or operational. Includes all battery-chain plants (mostly cells and packs).")
caveats_b <- c(
  "Capacity is nameplate, not output; pipeline capacity is announced or under construction and will not all be built.",
  "CIM tracks a fixed set of economies: absence of other potentially coercive or non-aligned plants is a coverage limit, not zero.",
  "Foreign-attributed capital counts only disclosed capital; ownership attribution follows the CM-FDI table's attribution_weight.",
  "AESC is filed under China (its parent is Envision); Stellantis under the Netherlands.")
fin_b <- sprintf(paste0("Operating cell capacity in China is %.1f times that of the US and trusted partners combined; counting every plant ",
                        "under construction or announced to 2030 the ratio falls to %.1f. Japanese and Korean parents account for %s of the ",
                        "$%.0fbn of foreign-attributed capital in US battery plants (%s already built)."),
                 ratio_op, ratio_all, pc(jk_share), fdi_total, pc(fdi_built_share))

yf_render("fig10b_battery_capacity_pipeline", "fig10",
  build = function() yf_panels(list(
    list(plot = fig10b_key(family = FAM), h = 0.26),
    list(plot = fig10b_cells_plot(cells, family = FAM, trusted_label = sprintf("Trusted partners\n(%d economies)", gcim_trusted_n)), h = 1.45, title = "Li-ion cell capacity, GWh per year"),
    list(plot = fig10b_fdi_plot(fdi, family = FAM), h = 1.8, title = "Foreign-attributed capital in US battery plants by parent's home economy, USD bn"))),
  body_h = 4.3, title = hl_b, subtitle = sub_b, notes = note_b, source = src_b,
  data = rbind(
    data.frame(panel = "cells_gwh", who = as.character(cells$group), status = as.character(cells$status), value = cells$value,
               n_projects = NA_integer_, stringsAsFactors = FALSE),
    data.frame(panel = "fdi_usd_bn", who = fdi$label, status = as.character(fdi$status2), value = fdi$usd_bn,
               n_projects = fdi$n_projects, stringsAsFactors = FALSE)),
  meta = list(headline = hl_b, caption = sub_b, finding = fin_b, caveats = caveats_b, vintage = vintage,
              status = status, placement = placement, version = "B"))

saveRDS(list(num = num, cells = cells, fdi = fdi, us_cp = us_cp, us_choice = us_choice, xc = xc, xc_gap = xc_gap, overlap = overlap,
             ratio_all = ratio_all, ratio_op = ratio_op, jk_share = jk_share, fdi_total = fdi_total, gcim_trusted_n = gcim_trusted_n),
        yf_processed("fig10_qc.rds"))
