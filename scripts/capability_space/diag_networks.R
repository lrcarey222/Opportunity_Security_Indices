# Industrial Capability Space diagnostics: Output D (innovation profile, patents), Output F (production
# network, BEA I-O), and the patent / input-output / co-location relatedness methods of Output E, plus the
# cross-method agreement table for the technology's focal sectors. Descriptive and exploratory only.
# Pure helpers: R/capability_space/cs_diag_networks.R (+ cs_analysis.R, cs_bea_io_mne.R).
# Per-technology code lists, labels and chart texts: config/capability_space/technologies/<tech>/networks.yml.
#
# Usage (from the repo root):
#   Rscript scripts/capability_space/diag_networks.R                      # auto: D, F, E methods, agreement
#   Rscript scripts/capability_space/diag_networks.R --technology=grid    # grid: outputs under diagnostics/grid/
#   Rscript scripts/capability_space/diag_networks.R --agreement-only     # re-run E agreement step only

suppressPackageStartupMessages({
  library(data.table)
  library(ggplot2)
})

args <- commandArgs(trailingOnly = TRUE)
agreement_only <- "--agreement-only" %in% args

root <- local({
  fa <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  start <- if (length(fa)) dirname(normalizePath(sub("^--file=", "", fa[1]), mustWork = FALSE)) else getwd()
  d <- normalizePath(start, winslash = "/", mustWork = FALSE)
  while (dirname(d) != d && !file.exists(file.path(d, "scripts", "utils", "capability_space_io.R"))) d <- dirname(d)
  d
})
source(file.path(root, "scripts", "utils", "capability_space_io.R"))
cfg <- cs_config(cs_find_root(root))
# Other workstreams add R/capability_space files concurrently; fall back to the files this script needs.
ok_engine <- tryCatch({ cs_source_engine(cfg$root); TRUE }, error = function(e) FALSE)
if (!ok_engine) for (f in c("cs_analysis.R", "cs_bea_io_mne.R", "cs_diag_networks.R", "cs_patents.R"))
  source(file.path(cfg$root, "R", "capability_space", f))

tech <- cs_diag_networks_parse_technology(args)
spec <- cs_tech_spec(cfg, tech, "networks")
if (is.null(spec)) stop("No spec config/capability_space/technologies/", tech, "/networks.yml")
SD <- spec$D; SE <- spec$E; SF <- spec$F; CH <- spec$charts

say <- function(...) message("[diag_networks:", tech, "] ", ...)
norm <- function(...) cs_path(cfg, "normalized", ...)
conc <- function(f) file.path(cfg$root, "data", "capability_space", "concordances", f)
SUBDIR <- spec$output_subdir %||% ""
out_dir <- function(slug) {
  d <- if (nzchar(SUBDIR)) cs_path(cfg, "diagnostics", SUBDIR, slug) else cs_path(cfg, "diagnostics", slug)
  dir.create(d, recursive = TRUE, showWarnings = FALSE); d
}
D_DIR <- out_dir("D_innovation_profile"); F_DIR <- out_dir("F_production_network"); E_DIR <- out_dir("E_relatedness")
wcsv <- function(x, dir, name) fwrite(x, file.path(dir, paste0(name, ".csv")))
save_png <- function(p, dir, name, width = 10, height = 6) ggsave(file.path(dir, paste0(name, ".png")), p, width = width, height = height, dpi = 150, bg = "white")
PAL <- CS_DIAG_NETWORKS_PALETTE
theme_cs <- theme_minimal(base_size = 11) +
  theme(panel.grid.minor = element_blank(), plot.title = element_text(face = "bold"),
        plot.caption = element_text(hjust = 0, colour = "#666666", size = 8), legend.position = "bottom",
        strip.text = element_text(face = "bold"))
# Chart texts from the spec; the technology's coverage note (if any) is appended to every caption.
ttl <- function(id) CH[[id]]$title
sbt <- function(id) CH[[id]]$subtitle
# D uses the patent note, F the industry note where the spec separates them; E uses both.
cap <- function(id) cs_diag_networks_caption(CH[[id]]$caption, switch(substr(id, 1, 1), D = CH$coverage_D, F = CH$coverage_F) %||% CH$coverage)
# Facet strips are wrapped at charts.strip_wrap characters when the spec sets it (long industry names are clipped otherwise).
strip_lab <- if (is.null(CH$strip_wrap)) "label_value" else label_wrap_gen(width = CH$strip_wrap)
NOUN <- SD$focal_noun

sectors <- fread(conc("relatedness_sectors.csv"))
extra <- if (!is.null(spec$extra_sectors_file)) fread(conc(spec$extra_sectors_file), colClasses = list(character = c("native_code", "naics_2017"))) else NULL
if (!is.null(extra)) {
  sectors[, naics_2017 := as.character(naics_2017)]
  sectors <- rbind(sectors, unique(extra[, .(sector_id, label, naics_2017, role, note = "")]), fill = TRUE)
}
extra_map <- function(m) if (is.null(extra)) NULL else extra[method == m, .(sector_id, native_system, native_code, mapping_quality, note)]
sector_label <- setNames(sectors$label, sectors$sector_id)

if (!agreement_only) {
# =====================================================================================================
# D. Innovation profile (USPTO PatentsView)
# =====================================================================================================
say("D: patents")
PV <- "uspto_patentsview"
PV_CLASS <- "CPC current (PatentsView release 2026-03-12); domains from patents_cpc_scope.csv (inferred)"
LAST_FILING_COMPLETE <- 2021L   # grants run to 2025-12-31; applications filed 2022+ are largely still pending
scope <- cs_patents_scope_set(fread(conc("patents_cpc_scope.csv")), "core")   # without the battery-stage overlay (Output K)
MAIN_DOMAINS <- unlist(SD$main_domains)
CSV_DOMAINS <- cs_diag_networks_csv_domains(scope, SD$csv_domains, SD$csv_domain_layers, cs_patents_scope_layer(scope$scope_id))
csv_dom <- function(d) d[domain %in% CSV_DOMAINS]
# Patent-level tables of this technology's scope set (spec D$patent_scope; see fetch_patents.R)
PT_PIS <- cs_patents_scope_table("patents_in_scope", SD$patent_scope)
PT_COOC <- cs_patents_scope_table("cooccurrence_subclass_period5_in_scope", SD$patent_scope)
PT_CIT <- cs_patents_scope_table("citation_flows_subclass_in_scope", SD$patent_scope)

dom_g <- fread(norm(PV, "counts_domain_grant_year.csv.gz"))[, year_basis := "grant_year"]
dom_f <- fread(norm(PV, "counts_domain_filing_year.csv.gz"))[, year_basis := "filing_year"]
dom <- rbind(dom_g, dom_f)
dom[, country_group := cs_diag_networks_country_group(country)]
dom_cg <- dom[, .(patents_frac = sum(frac)), by = .(domain = code, year_basis, year, country_group)]
dom_cg[, world_frac := sum(patents_frac), by = .(domain, year_basis, year)]
dom_cg[, share_of_domain_world := patents_frac / world_frac]
dom_cg[, truncation := ifelse(year_basis == "filing_year", cs_diag_networks_truncation_flag(year, LAST_FILING_COMPLETE), "complete")]
dom_cg[, `:=`(source_id = PV, indicator_id = ifelse(year_basis == "grant_year", "uspto_pv.grants_frac", "uspto_pv.grants_by_filing_year_frac"),
              classification = PV_CLASS)]
setcolorder(dom_cg, c("source_id", "indicator_id", "classification"))
dom_cg <- dom_cg[year >= 1976]
stopifnot(all(MAIN_DOMAINS %in% dom_cg$domain))
wcsv(csv_dom(dom_cg[order(domain, year_basis, year, country_group)]), D_DIR, "D1_domain_year_country_group")

# US composition: share of US-inventor (fractional) in-scope patents falling in each domain (domains overlap)
us_tot <- fread(norm(PV, "counts_total_grant_year.csv.gz"))
us_comp <- dom_cg[year_basis == "grant_year" & country_group == "USA", .(domain, year, us_patents_frac = patents_frac)]
us_comp <- merge(us_comp, us_tot[country == "USA", .(year, us_all_patents_frac = frac)], by = "year")
us_comp[, share_of_all_us_patents := us_patents_frac / us_all_patents_frac]
us_comp[, `:=`(source_id = PV, indicator_id = "uspto_pv.grants_frac", classification = PV_CLASS)]
wcsv(csv_dom(us_comp[order(domain, year)]), D_DIR, "D2_us_inventor_domain_composition")

world <- dom_cg[domain %in% MAIN_DOMAINS, .(patents = sum(patents_frac)), by = .(domain, year_basis, year)]
p <- ggplot(world, aes(year, patents / 1000, colour = year_basis)) +
  annotate("rect", xmin = LAST_FILING_COMPLETE + 0.5, xmax = 2025.5, ymin = -Inf, ymax = Inf, fill = "#efefef") +
  geom_line(linewidth = 0.7) + facet_wrap(~domain, ncol = 4, scales = "free_y") +
  scale_colour_manual(values = c(grant_year = PAL[1], filing_year = PAL[2]),
                      labels = c(grant_year = "by grant year", filing_year = "by US filing year (shaded 2022-25 incomplete)")) +
  labs(title = ttl("D1"),
       subtitle = "Fractional counts summed over inventor countries (= patents); a patent in two domains counts in both",
       x = NULL, y = "Patents (thousands)", colour = NULL, caption = cap("D1")) + theme_cs
save_png(p, D_DIR, "D1_domain_patents_over_time")

cg_cols <- c(USA = PAL[1], JPN = PAL[2], KOR = PAL[3], CHN = PAL[4], DEU = PAL[7], other = "#9c9c9c", unknown = "#d9d9d9")
cg <- dom_cg[domain %in% MAIN_DOMAINS & year_basis == "grant_year"]
# Country groups with no patent in a year have no row; fill them with 0 for the plot only, because geom_area otherwise
# interpolates across the gap and the stack exceeds 100% (sparse domains such as electrical_steel).
cg <- merge(CJ(domain = unique(cg$domain), year = unique(cg$year), country_group = unique(cg$country_group)),
            cg[, .(domain, year, country_group, share_of_domain_world)], by = c("domain", "year", "country_group"), all.x = TRUE)
cg[is.na(share_of_domain_world), share_of_domain_world := 0]
cg[, country_group := factor(country_group, levels = names(cg_cols))]
p <- ggplot(cg, aes(year, share_of_domain_world, fill = country_group)) + geom_area(colour = "white", linewidth = 0.1) +
  facet_wrap(~domain, ncol = 4) + scale_fill_manual(values = cg_cols) +
  scale_y_continuous(labels = scales::percent) +
  labs(title = ttl("D2"),
       subtitle = "Fractional counts: each patent split by its inventors' locations",
       x = NULL, y = "Share of domain patents", fill = "Inventor country", caption = cap("D2")) + theme_cs
save_png(p, D_DIR, "D2_inventor_country_shares_by_domain")

# Innovation-type hints and focal-patent co-classification from the patent-level in-scope table
need_layers <- !is.null(SD$d3_layer) || !is.null(SD$focal_layer)
pis_cols <- c("patent_id", "grant_year", "filing_year", "innovation_type_hints", "cpc_subclasses",
              if (need_layers) c("scope_layers", "domains"))
pis <- fread(norm(PV, paste0(PT_PIS, ".csv.gz")), select = pis_cols)
pis3 <- if (is.null(SD$d3_layer)) pis else pis[cs_diag_networks_has_any(scope_layers, SD$d3_layer)]
hint_types <- c("product", "process", "equipment", "materials", "software")
hints <- rbindlist(lapply(hint_types, function(h) pis3[cs_diag_networks_has_any(innovation_type_hints, h),
  .(patents_whole = .N), by = .(grant_year)][, innovation_type := h]))
hints <- merge(hints, pis3[, .(all_in_scope = .N, multi_type = sum(grepl(";", innovation_type_hints))), by = grant_year], by = "grant_year")
hints[, share_of_in_scope := patents_whole / all_in_scope]
hints[, `:=`(source_id = PV, indicator_id = paste0(PT_PIS, " (normalized table; whole counts)"),
             classification = "innovation type inferred from CPC (patents_cpc_scope.csv innovation_type_hint)")]
if (!is.null(SD$d3_layer)) hints[, patents_counted := paste0("scope layer ", SD$d3_layer, " (scope_layers)")]
wcsv(hints[order(innovation_type, grant_year)], D_DIR, "D3_innovation_type_inferred_from_cpc")
p <- ggplot(hints, aes(grant_year, patents_whole / 1000, colour = innovation_type)) + geom_line(linewidth = 0.7) +
  scale_colour_manual(values = setNames(PAL[1:5], hint_types)) +
  labs(title = ttl("D3"),
       subtitle = "Whole counts; a patent with CPC codes of several types counts under each",
       x = NULL, y = "Patents (thousands)", colour = "Type (inferred from CPC)", caption = cap("D3")) + theme_cs
save_png(p, D_DIR, "D3_innovation_type_inferred_from_cpc")

FOC <- unlist(SD$focal_subclasses)
ADJ <- lapply(SD$adjacent, unlist)
veh <- if (is.null(SD$focal_layer)) pis[cs_diag_networks_has_any(cpc_subclasses, FOC)] else pis[cs_diag_networks_has_any(scope_layers, SD$focal_layer)]
vadj <- rbindlist(lapply(names(ADJ), function(a) veh[, .(focal_patents = .N, with_adjacent = sum(cs_diag_networks_has_any(cpc_subclasses, ADJ[[a]]))),
                                                     by = grant_year][, adjacent := a]))
vadj[, share := with_adjacent / focal_patents]
vadj[, `:=`(source_id = PV, indicator_id = paste0(PT_PIS, " (normalized table; whole counts)"), classification = PV_CLASS,
            focal_set = if (is.null(SD$focal_layer)) paste(FOC, collapse = ";") else paste0("scope layer ", SD$focal_layer, " (GRD- scope rows)"))]
setnames(vadj, c("focal_patents", "focal_set"), paste0(NOUN, c("_patents", "_subclasses")))
wcsv(vadj[order(adjacent, grant_year)], D_DIR, paste0("D4_", NOUN, "_patents_coclassified_adjacent_by_year"))
p <- ggplot(vadj[grant_year >= 1980], aes(grant_year, share)) + geom_line(colour = PAL[1], linewidth = 0.7) +
  facet_wrap(~adjacent, ncol = SD$d4_ncol %||% 5) + scale_y_continuous(labels = scales::percent) +
  labs(title = ttl("D4"), subtitle = sbt("D4"), x = NULL, y = paste0("Share of ", NOUN, " patents"), caption = cap("D4")) + theme_cs
save_png(p, D_DIR, paste0("D4_", NOUN, "_coclassification_adjacent"))
if (isTRUE(SD$d4_by_domain)) {
  # Focal patents by technology domain (a patent in two domains counts in both), two grant periods.
  D4D <- unlist(SD$d4_domains)
  vd <- veh[grant_year >= 2006, .(domain = unlist(strsplit(domains, ";", fixed = TRUE))), by = .(patent_id, grant_year, cpc_subclasses)]
  vd <- vd[domain %in% D4D]
  vd[, period := ifelse(grant_year >= 2016, "2016-2025", "2006-2015")]
  vdd <- rbindlist(lapply(names(ADJ), function(a) vd[, .(domain_patents = .N, with_adjacent = sum(cs_diag_networks_has_any(cpc_subclasses, ADJ[[a]]))),
                                                     by = .(domain, period)][, adjacent := a]))
  vdd[, share := with_adjacent / domain_patents]
  vdd[, `:=`(source_id = PV, indicator_id = paste0(PT_PIS, " (normalized table; whole counts)"), classification = PV_CLASS)]
  wcsv(vdd[order(domain, period, adjacent)], D_DIR, paste0("D4_", NOUN, "_domain_coclassified_adjacent_by_period"))
  hd <- vdd[period == "2016-2025"]
  hd[, `:=`(domain = factor(domain, levels = rev(D4D)), adjacent = factor(adjacent, levels = names(ADJ)))]
  p <- ggplot(hd, aes(adjacent, domain, fill = share)) + geom_tile(colour = "white", linewidth = 0.3) +
    geom_text(aes(label = ifelse(share >= 0.005, scales::percent(share, accuracy = 1), "")), size = 2.6,
              colour = ifelse(hd$share > 0.25, "white", "#333333")) +
    scale_fill_gradient(low = "#e8f1fc", high = "#0e3d7e", labels = scales::percent) +
    labs(title = ttl("D4_domain"), subtitle = sbt("D4_domain"), x = NULL, y = NULL, fill = "Share", caption = cap("D4_domain")) +
    theme_cs + theme(axis.text.x = element_text(angle = 30, hjust = 1, size = 8), panel.grid = element_blank(), legend.position = "right")
  save_png(p, D_DIR, paste0("D4_", NOUN, "_domain_coclassification_heatmap_2016_2025"))
}
n_pis <- nrow(pis); rm(pis, pis3, veh); invisible(gc())

# Co-classification network (in-scope patents, all their subclasses, 5-year grant periods)
cooc <- fread(norm(PV, paste0(PT_COOC, ".csv.gz")))
cf <- fread(norm(PV, paste0(PT_CIT, ".csv.gz")))
IN_SCOPE_SUB <- sort(unique(cf$code_citing))
periods <- sort(unique(cooc$period))
links_all <- rbindlist(lapply(periods, function(pr) {
  m <- cs_diag_networks_cooc_matrix(cooc[period == pr])
  l <- as.data.table(cs_diag_networks_links(m))[, period := pr]
  l
}))
links_all[, truncation := ifelse(cs_diag_networks_period_end(period) > 2020, "recent_period_reclassification_sensitive", "complete")]
links_all[, `:=`(source_id = PV, indicator_id = paste0(PT_COOC, " (normalized table)"), classification = PV_CLASS)]
links_core <- links_all[code_a %in% IN_SCOPE_SUB & code_b %in% IN_SCOPE_SUB]
touch_foc <- function(d) if (identical(SD$d5_links_scope, "focal")) d[code_a %in% FOC | code_b %in% FOC] else d
wcsv(touch_foc(links_core)[order(period, -n_patents)], D_DIR, "D5_coclassification_links_in_scope_subclasses")
top_links <- touch_foc(links_all[!grepl("^Y", code_a) & !grepl("^Y", code_b)])[order(period, -n_patents)][, head(.SD, 25), by = period]
wcsv(top_links, D_DIR, "D5_top_coclassification_links_by_period")
adj_codes <- unlist(SD$d5_adjacent_subclasses)
veh_adj <- links_all[(code_a %in% FOC & code_b %in% adj_codes) | (code_b %in% FOC & code_a %in% adj_codes)]
veh_adj[, `:=`(focal_subclass = ifelse(code_a %in% FOC, code_a, code_b), adjacent_subclass = ifelse(code_a %in% FOC, code_b, code_a))]
veh_adj[, `:=`(focal_subclass_patents = ifelse(code_a %in% FOC, n_a, n_b))]
veh_adj[, share_of_focal_subclass := n_patents / focal_subclass_patents]
veh_adj <- veh_adj[, .(source_id, indicator_id, classification, period, focal_subclass, adjacent_subclass, n_patents,
                       focal_subclass_patents, share_of_focal_subclass, association, truncation)][order(period, focal_subclass, -n_patents)]
setnames(veh_adj, c("focal_subclass", "focal_subclass_patents", "share_of_focal_subclass"),
         c(paste0(NOUN, "_subclass"), paste0(NOUN, "_subclass_patents"), paste0("share_of_", NOUN, "_subclass")))
wcsv(veh_adj, D_DIR, paste0("D5_", NOUN, "_subclass_adjacent_links_by_period"))
HEAT <- c(FOC, unlist(SD$heatmap_extra))
hm <- links_core[period == "2021-2025" & code_a %in% HEAT & code_b %in% HEAT]
hm <- rbind(hm[, .(a = code_a, b = code_b, association)], hm[, .(a = code_b, b = code_a, association)])
hm[, `:=`(a = factor(a, levels = HEAT), b = factor(b, levels = rev(HEAT)))]
p <- ggplot(hm, aes(a, b, fill = association)) + geom_tile(colour = "white", linewidth = 0.2) +
  scale_fill_gradient(low = "#e8f1fc", high = "#0e3d7e", na.value = "white", trans = "sqrt") +
  labs(title = ttl("D5"),
       subtitle = "Association strength = patents with both / sqrt(patents with each); blank = no shared patents",
       x = NULL, y = NULL, fill = "Association (sqrt scale)", caption = cap("D5")) +
  theme_cs + theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1, size = 7), axis.text.y = element_text(size = 7),
                   legend.position = "right", panel.grid = element_blank())
save_png(p, D_DIR, "D5_coclassification_heatmap_2021_2025")

# Citation flows: knowledge sources of the focal subclasses and users of their knowledge
grp_map <- c(setNames(rep(SD$focal_group, length(FOC)), FOC), unlist(SD$citation_groups))
grp_levels <- c(unlist(SD$group_levels), SD$other_group)
collapse_grp <- function(g) { g <- cs_diag_networks_rename(g, SD$group_rename); ifelse(g %in% unlist(SD$group_levels), g, SD$other_group) }
cfp <- cf[period != "all"]
src <- cfp[code_citing %in% FOC, .(citations_frac = sum(frac)), by = .(period, cited_group = collapse_grp(cs_diag_networks_cpc_group(code_cited, grp_map)))]
src[, share := citations_frac / sum(citations_frac), by = period]
src[, direction := SD$direction_sources]
usr <- cfp[code_cited %in% FOC & !code_citing %in% FOC, .(citations_frac = sum(frac)),
           by = .(period, citing_group = collapse_grp(cs_diag_networks_cpc_group(code_citing, grp_map)))]
usr[, share := citations_frac / sum(citations_frac), by = period]
usr[, direction := SD$direction_users]
flows_out <- rbind(src[, .(direction, period, group = cited_group, citations_frac, share)],
                   usr[, .(direction, period, group = citing_group, citations_frac, share)])
flows_out[, truncation := ifelse(period == "2021-2025", "incomplete_recent", "complete")]
flows_out[, `:=`(source_id = PV, indicator_id = paste0(PT_CIT, " (normalized table; frac)"), classification = PV_CLASS)]
wcsv(flows_out[order(direction, period, -share)], D_DIR, paste0("D6_", NOUN, "_citation_sources_and_users"))
fp <- flows_out[cs_diag_networks_period_end(period) >= 1990]
fp[, group := factor(group, levels = grp_levels)]
fp[, period_lab := ifelse(period == "2021-2025", "2021-25*", sub("^(\\d{4})-\\d{2}(\\d{2})$", "\\1-\\2", period))]
p <- ggplot(fp, aes(period_lab, share, fill = group)) + geom_col(colour = "white", linewidth = 0.2, width = 0.8) +
  facet_wrap(~direction, ncol = 2) + scale_fill_manual(values = setNames(c(PAL[seq_len(length(grp_levels) - 1)], "#9c9c9c"), grp_levels)) +
  scale_y_continuous(labels = scales::percent) + guides(fill = guide_legend(ncol = 3)) +
  labs(title = ttl("D6"), subtitle = sbt("D6"),
       x = "Grant period of citing patent (* recent: incomplete)", y = "Share of citations (fractional)", fill = NULL, caption = cap("D6")) +
  theme_cs + theme(axis.text.x = element_text(angle = 45, hjust = 1, size = 8), legend.text = element_text(size = 8))
save_png(p, D_DIR, paste0("D6_", NOUN, "_citation_sources_and_users"))

# =====================================================================================================
# E (patent methods): co-classification and citation profiles over relatedness_sectors.csv
# =====================================================================================================
say("E: patent relatedness")
pmap <- rbind(fread(conc("relatedness_sectors_patent.csv")), extra_map("patent"))
stopifnot(all(pmap$sector_id %in% sectors$sector_id), all(pmap$native_code %in% IN_SCOPE_SUB))
LATEST <- c("2016-2020", "2021-2025")
cc <- cooc[period %in% LATEST, .(n_patents = sum(n_patents)), by = .(code_a, code_b)]
M <- cs_diag_networks_cooc_matrix(cc)
diag(M) <- 0
SV <- cs_diag_networks_sector_rows(M, pmap)
S_cooc <- cs_cosine_rows(SV)
nb_cooc <- outer(rowSums(SV > 0), rowSums(SV > 0), pmin)
dimnames(nb_cooc) <- dimnames(S_cooc)
note_p <- "CPC subclass sets per sector are inferred (relatedness_sectors_patent.csv); in-scope patents only; grant periods 2016-2025; diagonal (own-subclass counts) excluded"
rel_cooc <- cs_diag_networks_relatedness_long(S_cooc, "patent_coclassification", nb_cooc, paste0(note_p, "; n_basis = min nonzero co-classified subclasses of the pair"))
wcsv(rel_cooc, E_DIR, "patent_coclassification")

cl <- cf[period %in% LATEST & code_cited != "UNCLASSIFIED", .(frac = sum(frac)), by = .(code_citing, code_cited)]
CM <- cs_long_to_matrix(cl, "code_citing", "code_cited", "frac")
CV <- cs_diag_networks_sector_rows(CM, pmap)
S_cit <- cs_cosine_rows(CV)
nb_cit <- outer(rowSums(CV > 0), rowSums(CV > 0), pmin); dimnames(nb_cit) <- dimnames(S_cit)
rel_cit <- cs_diag_networks_relatedness_long(S_cit, "patent_citation", nb_cit,
  "Cosine of cited-subclass distributions (fractional US patent citations made by the sector's in-scope patents granted 2016-2025); n_basis = min cited subclasses of the pair")
wcsv(rel_cit, E_DIR, "patent_citation")

# =====================================================================================================
# F. Production network (BEA I-O)
# =====================================================================================================
say("F: input-output")
bn <- fread(conc("bea_io_naics.csv"))
lab_det <- unique(bn[level == "detail", .(code = bea_code, label)], by = "code")
lab_sum <- unique(bn[level == "summary", .(code = bea_code, label)], by = "code")
lab <- function(code, tab) { l <- tab$label[match(code, tab$code)]; ifelse(is.na(l), code, l) }
DET <- "bea_io_detail"; SUM <- "bea_io_summary"
DET_CLASS <- "BEA I-O detail 2017 benchmark (2024 comprehensive-update vintage, xlsx)"
SUM_CLASS_X <- "BEA I-O summary (2024 comprehensive-update vintage, xlsx, 1997-2023)"
SUM_CLASS_API <- "BEA I-O summary (2026 annual-update vintage, API, 1997-2025)"
rd <- function(lvl, tab, yr = NULL) {
  d <- fread(norm(if (lvl == "detail") DET else SUM, sprintf("io_%s_%s.csv.gz", lvl, tab)), select = c("row_code", "col_code", "value", "year"))
  if (!is.null(yr)) d <- d[year %in% yr]
  d[is.na(value), value := 0]
  d
}
is_comm <- function(x) !grepl("^(T0|V0|S00|F0|F1)", x) & !x %in% c("Used", "Other", "V001", "V002", "V003")
OWN <- unlist(SF$own_codes)
OWN_FLAG <- SF$f4$own_flag_column
TGT <- SF$summary_target
add_cov_flag <- function(d) { if (!is.null(SF$summary_coverage_flag)) d[, coverage_flag := SF$summary_coverage_flag]; d }

dr <- rd("detail", "direct_requirements_cxi", 2017)
ub <- rd("detail", "use_before_redefinitions_pro", 2017)
mb <- rd("detail", "import_matrix_before_redefinitions", 2017)
ua <- rd("detail", "use_after_redefinitions_pro", 2017)
A <- cs_long_to_matrix(dr[is_comm(row_code)], "row_code", "col_code", "value")
U <- cs_long_to_matrix(ub, "row_code", "col_code", "value")
Mi <- cs_long_to_matrix(mb, "row_code", "col_code", "value")
Mi <- Mi[intersect(rownames(Mi), rownames(U)), intersect(colnames(Mi), colnames(U))]
Mfull <- U * 0; Mfull[rownames(Mi), colnames(Mi)] <- Mi
g_before <- U["T008", ]; g_after <- cs_long_to_matrix(ua, "row_code", "col_code", "value")["T008", ]
inds <- colnames(A)
stopifnot(all(OWN %in% inds))

# F1 upstream suppliers (before redefinitions, consistent with the import matrix; published DR after redefinitions alongside)
up_cols <- lapply(SF$buyers, unlist)
comm <- rownames(U)[is_comm(rownames(U))]
up <- rbindlist(lapply(names(up_cols), function(nm) {
  j <- up_cols[[nm]]; gj <- sum(g_before[j]); ga <- sum(g_after[j])
  data.table(buyer = nm, commodity = comm,
             coef_total_before = rowSums(U[comm, j, drop = FALSE]) / gj,
             coef_imported_before = rowSums(Mfull[comm, j, drop = FALSE]) / gj,
             dr_published_after = as.numeric(A[comm, j, drop = FALSE] %*% g_after[j]) / ga)
}))
up[, coef_domestic_before := pmax(coef_total_before - coef_imported_before, 0)]
up[, import_share := ifelse(coef_total_before > 0, coef_imported_before / coef_total_before, NA_real_)]
up[, commodity_label := lab(commodity, lab_det)]
up <- up[order(buyer, -coef_total_before)][, rank := seq_len(.N), by = buyer]
up[, `:=`(source_id = DET, indicator_id = "use_before_redefinitions_pro / import_matrix_before_redefinitions / direct_requirements_cxi (normalized)",
          classification = DET_CLASS, year = 2017L)]
wcsv(up[rank <= 30], F_DIR, "F1_upstream_suppliers_detail_2017")
imp_summary <- up[, .(intermediate_coef_total = sum(coef_total_before), imported = sum(coef_imported_before)), by = buyer][, import_content_of_intermediates := imported / intermediate_coef_total]
wcsv(imp_summary[, `:=`(source_id = DET, classification = DET_CLASS, year = 2017L)], F_DIR, "F1_import_content_detail_2017")
pu <- up[rank <= 12]
pu <- melt(pu, id.vars = c("buyer", "commodity_label", "rank"), measure.vars = c("coef_domestic_before", "coef_imported_before"), variable.name = "origin")
pu[, origin := factor(ifelse(origin == "coef_domestic_before", "domestic", "imported (import-proportionality)"), levels = c("imported (import-proportionality)", "domestic"))]
pu[, item := paste0(buyer, "__", sprintf("%02d", 99 - rank), " ", substr(commodity_label, 1, 42))]
f1_ncol <- SF$f1_ncol %||% 2
p <- ggplot(pu, aes(value, item, fill = origin)) + geom_col(width = 0.75) + facet_wrap(~buyer, scales = "free", ncol = f1_ncol, labeller = strip_lab) +
  scale_y_discrete(labels = function(x) sub("^.*__\\d{2} ", "", x)) + scale_fill_manual(values = c(domestic = PAL[1], `imported (import-proportionality)` = PAL[2])) +
  labs(title = ttl("F1"),
       subtitle = "Dollars of each commodity purchased per dollar of industry output (before redefinitions, producers' prices)",
       x = "USD per USD of output", y = NULL, fill = NULL, caption = cap("F1")) +
  theme_cs + theme(axis.text.y = element_text(size = 7))
save_png(p, F_DIR, "F1_upstream_suppliers_detail_2017", width = if (f1_ncol > 2) 13 else 10, height = if (length(up_cols) > 4) 8 else 6)

# F2 summary target over time (all 2024 xlsx vintage): direct total vs domestic; total requirements domestic vs all-origin
say("F: summary time series")
sub_ <- rd("summary", "use_before_redefinitions_pro"); smi <- rd("summary", "import_matrix_before_redefinitions")
sua <- rd("summary", "use_after_redefinitions_pro"); sma <- rd("summary", "make_after_redefinitions")
sdom <- rd("summary", "total_domestic_requirements_cxc"); sdr <- rd("summary", "direct_requirements_cxi")
sapi <- rd("summary", "total_requirements_cxc", 2017)
ts <- rbindlist(lapply(1997:2023, function(y) {
  Ub <- cs_long_to_matrix(sub_[year == y], "row_code", "col_code", "value")
  Mb <- cs_long_to_matrix(smi[year == y], "row_code", "col_code", "value")
  cm <- rownames(Ub)[is_comm(rownames(Ub)) | rownames(Ub) %in% c("Used", "Other")]
  mrow <- intersect(cm, rownames(Mb))
  imp <- setNames(rep(0, length(cm)), cm); if (TGT %in% colnames(Mb)) imp[mrow] <- Mb[mrow, TGT]
  gmv <- Ub["T008", TGT]
  # all-origin total requirements recomputed from after-redefinitions make/use (same vintage as the published domestic table)
  Ua <- cs_long_to_matrix(sua[year == y], "row_code", "col_code", "value")
  Va <- cs_long_to_matrix(sma[year == y], "row_code", "col_code", "value")
  ii <- intersect(rownames(Va), colnames(Ua)); ii <- ii[is_comm(ii)]
  cc2 <- intersect(rownames(Ua), colnames(Va)); cc2 <- cc2[is_comm(cc2) | cc2 %in% c("Used", "Other")]
  R <- cs_bea_io_mne_requirements(Ua[cc2, ii], Va[ii, cc2], g = Ua["T008", ii], q = Va["T007", cc2], scrap = "Used")
  totc <- R$CxC[, TGT]
  dm <- cs_long_to_matrix(sdom[year == y], "row_code", "col_code", "value")[, TGT]
  drp <- cs_long_to_matrix(sdr[year == y], "row_code", "col_code", "value")[, TGT]
  data.table(year = y, commodity = cm, direct_total_before = Ub[cm, TGT] / gmv, direct_imported_before = imp / gmv,
             direct_published_after = drp[cm], total_req_all_origin_recomputed = totc[cm], total_req_domestic_published = dm[cm])
}))
ts[, direct_domestic_before := pmax(direct_total_before - direct_imported_before, 0)]
ts[, commodity_label := lab(commodity, lab_sum)]
# QA: recomputed all-origin total requirements (2024 vintage) vs API (2026 vintage) for 2017 - different vintages, comparison only
api17 <- cs_long_to_matrix(sapi[year == 2017], "row_code", "col_code", "value")[, TGT]
qa <- merge(ts[year == 2017, .(commodity, recomputed_2024_vintage = total_req_all_origin_recomputed)],
            data.table(commodity = names(api17), api_2026_vintage = api17), by = "commodity")
qa_r <- suppressWarnings(cor(qa$recomputed_2024_vintage, qa$api_2026_vintage, use = "complete.obs"))
say("QA recompute vs API 2017 correlation: ", round(qa_r, 4))
wcsv(qa[, `:=`(note = "QA only: different BEA vintages, not combined in any calculation")], F_DIR, "F2_qa_recomputed_total_vs_api_2017")
ts[, `:=`(source_id = SUM, classification = SUM_CLASS_X,
          indicator_id = paste0("use/import before redefinitions; make/use after redefinitions (recomputed CxC); total_domestic_requirements_cxc; io_sum.direct_req_cxi_", tolower(TGT)))]
ts[, domestic_share_of_total_req := ifelse(total_req_all_origin_recomputed > 0, total_req_domestic_published / total_req_all_origin_recomputed, NA_real_)]
add_cov_flag(ts)
top_sup <- ts[year >= 2019 & commodity != TGT, .(m = mean(direct_total_before)), by = commodity][order(-m)][1:8, commodity]
wcsv(ts[commodity %in% c(TGT, top_sup) | commodity %in% ts[year == 2023][order(-direct_total_before)][1:15, commodity]][order(commodity, year)],
     F_DIR, paste0("F2_", TGT, "_suppliers_summary_1997_2023"))
agg <- ts[, .(direct_total = sum(direct_total_before, na.rm = TRUE), direct_imported = sum(direct_imported_before, na.rm = TRUE)), by = year]
agg[, import_share_of_direct_inputs := direct_imported / direct_total]
agg[, `:=`(source_id = SUM, classification = SUM_CLASS_X, indicator_id = "use/import before redefinitions (summary)")]
wcsv(add_cov_flag(agg), F_DIR, paste0("F2_", TGT, "_import_content_1997_2023"))
P_DIRECT <- sprintf("Direct requirements (per $ of %s output)", TGT)
p2 <- melt(ts[commodity %in% top_sup], id.vars = c("year", "commodity_label"),
           measure.vars = c("direct_total_before", "direct_domestic_before", "total_req_all_origin_recomputed", "total_req_domestic_published"))
p2[, panel := ifelse(grepl("^direct", variable), P_DIRECT, sprintf("Total requirements (per $ of %s final demand)", TGT))]
p2[, origin := ifelse(grepl("domestic", variable), "domestic only", "all origins (domestic + imported)")]
p2[, commodity_label := substr(commodity_label, 1, 38)]
p <- ggplot(p2[panel == P_DIRECT], aes(year, value, colour = origin)) + geom_line(linewidth = 0.7) +
  facet_wrap(~commodity_label, ncol = 4, scales = "free_y", labeller = strip_lab) + scale_colour_manual(values = c(PAL[1], PAL[2])) +
  labs(title = ttl("F2_direct"),
       subtitle = sprintf("USD of commodity per USD of %s output; domestic = use less import matrix (before redefinitions)", TGT),
       x = NULL, y = "USD per USD", colour = NULL, caption = cap("F2_direct")) +
  theme_cs + theme(plot.title = element_text(size = 11))
save_png(p, F_DIR, paste0("F2_", TGT, "_direct_requirements_domestic_vs_total"))
p <- ggplot(p2[panel != P_DIRECT], aes(year, value, colour = origin)) + geom_line(linewidth = 0.7) +
  facet_wrap(~commodity_label, ncol = 4, scales = "free_y", labeller = strip_lab) + scale_colour_manual(values = c(PAL[1], PAL[2])) +
  labs(title = ttl("F2_total"),
       subtitle = sprintf("Commodity output required per USD of %s final demand; domestic (published) vs all origins (recomputed, same vintage)", TGT),
       x = NULL, y = "USD per USD", colour = NULL, caption = cap("F2_total")) +
  theme_cs + theme(plot.title = element_text(size = 11))
save_png(p, F_DIR, paste0("F2_", TGT, "_total_requirements_domestic_vs_total"))

# F3 downstream users of the technology's commodities (detail 2017, before redefinitions)
S3 <- SF$f3
fd_cols <- colnames(U)[grepl("^F", colnames(U)) & colnames(U) != "F05000"]
use_cols <- c(inds, fd_cols)
fd_lab <- function(x) cs_diag_networks_fd_label(x, S3$fd_labels)
users_of <- function(rows) {
  pr_rows <- intersect(rows, rownames(U))
  v <- colSums(U[pr_rows, use_cols, drop = FALSE]); vd <- colSums(pmax(U[pr_rows, use_cols, drop = FALSE] - Mfull[pr_rows, use_cols, drop = FALSE], 0))
  users <- data.table(user_code = use_cols, use_all_origin = v, use_domestic = vd)
  users[, user_group := cs_diag_networks_user_group(user_code, S3$user_groups, fd_cols, S3$fd_labels)]
  users[, user_label := ifelse(user_code %in% fd_cols, fd_lab(user_code), lab(user_code, lab_det))]
  users[, share_all_origin := use_all_origin / sum(use_all_origin)]
  users
}
if (S3$type == "commodity_users_grouped") {
  users <- users_of(unlist(S3$rows))
  users[, `:=`(source_id = DET, classification = DET_CLASS, year = 2017L, indicator_id = S3$indicator_id, note = S3$note)]
  wcsv(users[use_all_origin != 0][order(-use_all_origin)], F_DIR, S3$csv)
  ug <- users[, .(share = sum(share_all_origin)), by = user_group][order(-share)]
  oth <- users[user_group == "Other industries"][order(-use_all_origin)][1:10, .(user_group = paste0("  ", substr(user_label, 1, 45)), share = share_all_origin)]
  pu3 <- rbind(ug[, .(user_group, share, kind = "group")], oth[, .(user_group, share, kind = "largest 'other industries'")])
  pu3[, user_group := factor(user_group, levels = rev(user_group))]
  p <- ggplot(pu3, aes(share, user_group, fill = kind)) + geom_col(width = 0.75) + scale_x_continuous(labels = scales::percent) +
    scale_fill_manual(values = c(group = PAL[1], `largest 'other industries'` = "#9c9c9c")) +
    labs(title = ttl("F3"), subtitle = sbt("F3"), x = "Share of total use", y = NULL, fill = NULL, caption = cap("F3")) + theme_cs
  save_png(p, F_DIR, S3$csv)
} else if (S3$type == "commodity_users_by_row") {
  users <- rbindlist(lapply(unlist(S3$rows), function(r) users_of(r)[, `:=`(commodity = r, commodity_label = lab(r, lab_det))]))
  setcolorder(users, c("commodity", "commodity_label"))
  users[, `:=`(source_id = DET, classification = DET_CLASS, year = 2017L, indicator_id = S3$indicator_id, note = S3$note)]
  wcsv(users[use_all_origin != 0][order(commodity, -use_all_origin)], F_DIR, S3$csv)
  ug <- users[, .(share = sum(share_all_origin)), by = .(commodity, commodity_label, user_group)]
  g_ord <- ug[, .(m = mean(share)), by = user_group][order(m), user_group]
  ug[, `:=`(user_group = factor(user_group, levels = g_ord),
            facet = paste(commodity, substr(commodity_label, 1, 40)),
            kind = ifelse(user_group %in% c(names(S3$user_groups), "Other industries"), "intermediate use", "final demand"))]
  p <- ggplot(ug[share > 0], aes(share, user_group, fill = kind)) + geom_col(width = 0.75) + facet_wrap(~facet, ncol = 3, labeller = strip_lab) +
    scale_x_continuous(labels = scales::percent) +
    scale_fill_manual(values = c(`intermediate use` = PAL[1], `final demand` = PAL[2])) +
    labs(title = ttl("F3"), subtitle = sbt("F3"), x = "Share of total use", y = NULL, fill = NULL, caption = cap("F3")) +
    theme_cs + theme(axis.text.y = element_text(size = 7), strip.text = element_text(size = 8))
  save_png(p, F_DIR, S3$csv, width = 13, height = 8)
} else stop("unknown F3 type: ", S3$type)

obs <- fread(cs_path(cfg, "observations", "cs_derived_bea_io.csv.gz"),
             select = c("indicator_id", "classification_version", "classification_code", "period", "value", "status", "source_series_id"))
S4 <- SF$f4
if (S4$type == "intermediate_sales_share") {
  # F4 dependence on the technology's demand (derived indicators io_drv.share_sales_to_*)
  dep_d <- obs[indicator_id %in% c(S4$detail_indicator, S4$detail_indicator_narrow) & period == 2017]
  dep_d <- dcast(dep_d, classification_code + classification_version ~ indicator_id, value.var = "value")
  dep_d[, `:=`(label = lab(classification_code, lab_det), own = classification_code %in% OWN, source_id = "cs_derived_bea_io", period = 2017L)]
  setnames(dep_d, "own", OWN_FLAG)
  setorderv(dep_d, S4$detail_indicator, -1, na.last = TRUE)
  wcsv(dep_d, F_DIR, S4$detail_csv)
  dd <- dep_d[get(OWN_FLAG) == FALSE & !is.na(get(S4$detail_indicator)) & !grepl("^S00", classification_code)][1:20]
  dd[, label := factor(substr(label, 1, 55), levels = rev(unique(substr(label, 1, 55))))]
  dd2 <- melt(dd, id.vars = "label", measure.vars = c(S4$detail_indicator, S4$detail_indicator_narrow))
  dd2[, variable := ifelse(variable == S4$detail_indicator, S4$legend_all, S4$legend_narrow)]
  p <- ggplot(dd2, aes(value, label, fill = variable)) + geom_col(position = position_dodge(width = 0.8), width = 0.75) +
    scale_x_continuous(labels = scales::percent) + scale_fill_manual(values = c(PAL[1], PAL[3])) +
    labs(title = ttl("F4_detail"), subtitle = sbt("F4_detail"), x = "Share of commodity output", y = NULL, fill = NULL, caption = cap("F4_detail")) +
    theme_cs + theme(axis.text.y = element_text(size = 7))
  save_png(p, F_DIR, "F4_dependence_on_mv_demand_detail_2017")
  dep_s <- obs[indicator_id == S4$summary_indicator]
  dep_s[, label := lab(classification_code, lab_sum)]
  wcsv(dep_s[, `:=`(source_id = "cs_derived_bea_io")][order(classification_code, period)], F_DIR, S4$summary_csv)
  tops <- dep_s[period >= 2019 & classification_code != TGT, .(m = mean(value, na.rm = TRUE)), by = classification_code][order(-m)][1:7, classification_code]
  p <- ggplot(dep_s[classification_code %in% tops], aes(period, value, colour = substr(label, 1, 40))) + geom_line(linewidth = 0.7) +
    scale_colour_manual(values = PAL[1:7]) + scale_y_continuous(labels = scales::percent) +
    labs(title = ttl("F4_summary"), subtitle = sbt("F4_summary"), x = NULL, y = "Share of commodity output", colour = NULL, caption = cap("F4_summary")) +
    theme_cs + guides(colour = guide_legend(ncol = 2))
  save_png(p, F_DIR, "F4_dependence_on_mv_demand_summary")
} else if (S4$type == "capital_demand") {
  # F4 (grid): equipment bought as capital. (a) final-demand / construction channels of each grid commodity
  # (detail 2017, from the F3 user table); (b) the same channels for summary 335, 1997-2023; (c) BEA Fixed Assets
  # investment in electric T&D equipment and power structures; (d) commodities dependent on grid makers' purchases.
  ch <- copy(users)
  ch[, channel := cs_diag_networks_rename(user_group, S4$channels)]
  ch[!channel %in% unlist(S4$channels), channel := ifelse(user_code %in% fd_cols, S4$channel_other_final, S4$channel_other_intermediate)]
  chs <- ch[, .(use_all_origin = sum(use_all_origin), use_domestic = sum(use_domestic)), by = .(commodity, commodity_label, channel)]
  chs[, `:=`(share_all_origin = use_all_origin / sum(use_all_origin), share_domestic = use_domestic / sum(use_domestic)), by = commodity]
  chs[, `:=`(source_id = DET, classification = DET_CLASS, year = 2017L, indicator_id = S3$indicator_id,
             note = "Channels group the F3 user table; investment = private + government fixed-investment columns; construction = intermediate use by 23xxxx")]
  wcsv(chs[order(commodity, -share_all_origin)], F_DIR, "F4_capital_channels_detail_2017")
  ch_levels <- c(unique(unlist(S4$channels)), S4$channel_other_intermediate, S4$channel_other_final)
  chs[, `:=`(channel = factor(channel, levels = rev(ch_levels)), item = paste(commodity, substr(commodity_label, 1, 45)))]
  p <- ggplot(chs, aes(share_all_origin, item, fill = channel)) + geom_col(width = 0.7) +
    scale_x_continuous(labels = scales::percent) +
    scale_fill_manual(values = setNames(c(PAL[1], PAL[3], PAL[4], "#9c9c9c", "#d0d0d0"), ch_levels), breaks = ch_levels) +
    labs(title = ttl("F4_capital"), subtitle = sbt("F4_capital"), x = "Share of total use", y = NULL, fill = NULL, caption = cap("F4_capital")) +
    theme_cs + guides(fill = guide_legend(nrow = 2))
  save_png(p, F_DIR, "F4_capital_channels_detail_2017", width = 12)

  sch <- lapply(S4$summary_columns, unlist)
  s4 <- rbindlist(lapply(sort(unique(sub_$year)), function(y) {
    Uy <- cs_long_to_matrix(sub_[year == y], "row_code", "col_code", "value")
    if (!TGT %in% rownames(Uy)) return(NULL)
    cols <- colnames(Uy)[(is_comm(colnames(Uy)) | grepl("^F", colnames(Uy))) & colnames(Uy) != "F050"]
    tot <- sum(Uy[TGT, cols])
    data.table(year = y, cs_diag_networks_channel_sums(Uy, TGT, sch, tot), total_use = tot)
  }))
  s4[, `:=`(commodity = TGT, commodity_label = lab(TGT, lab_sum), source_id = SUM, classification = SUM_CLASS_X,
            indicator_id = "use_before_redefinitions_pro (summary; row 335; denominator = intermediate + final use excl. imports column)")]
  wcsv(add_cov_flag(s4)[order(channel, year)], F_DIR, paste0("F4_", TGT, "_use_channels_summary_1997_2023"))
  p <- ggplot(s4, aes(year, share, colour = channel)) + geom_line(linewidth = 0.7) +
    scale_colour_manual(values = setNames(PAL[seq_along(sch)], names(sch))) + scale_y_continuous(labels = scales::percent) +
    labs(title = ttl("F4_summary"), subtitle = sbt("F4_summary"), x = NULL, y = "Share of total use", colour = NULL, caption = cap("F4_summary")) +
    theme_cs + guides(colour = guide_legend(ncol = 3))
  save_png(p, F_DIR, paste0("F4_", TGT, "_use_channels_summary"))

  FA <- S4$fixed_assets
  fa_assets <- unlist(FA$assets)
  fa <- fread(cs_path(cfg, "observations", "bea_fixed_assets_detail.csv.gz"),
              select = c("indicator_id", "classification_code", "period", "value", "unit", "status", "vintage", "quality_flag"))
  fa[, `:=`(industry = sub("\\|.*$", "", classification_code), asset = sub("^.*\\|", "", classification_code))]
  fa <- fa[asset %in% names(fa_assets) & period >= FA$first_year]
  fas <- fa[, .(electric_power = sum(value[industry == FA$industry], na.rm = TRUE), all_industries = sum(value, na.rm = TRUE),
                n_industries = uniqueN(industry)), by = .(indicator_id, unit, asset, period, vintage)]
  fas[, `:=`(electric_power_share = ifelse(all_industries > 0, electric_power / all_industries, NA_real_), asset_label = fa_assets[asset],
             industry = FA$industry, industry_label = FA$industry_label, source_id = "bea_fixed_assets_detail",
             quality_flag = "caution", note = "Detailed industry-by-asset estimates (lower quality than published aggregates); all_industries = sum over BEA Fixed Assets private industries; real values are fixed-cost 2017 dollars, summed")]
  wcsv(fas[order(indicator_id, asset, period)], F_DIR, "F4_fixed_assets_electric_investment")
  pf <- rbind(fas[, .(indicator_id, period, value = electric_power, series = paste0(asset_label, " (", FA$industry_label, ")"))],
              fas[asset == names(fa_assets)[1], .(indicator_id, period, value = all_industries, series = paste0(fa_assets[1], " (all private industries)"))])
  pf[, panel := ifelse(grepl("real", indicator_id), "Real (fixed-cost 2017 dollars, billions)", "Nominal (current dollars, billions)")]
  p <- ggplot(pf, aes(period, value / 1000, colour = series)) + geom_line(linewidth = 0.7) + facet_wrap(~panel, ncol = 2) +
    scale_colour_manual(values = setNames(PAL[1:4], unique(pf$series))) +
    labs(title = ttl("F4_fixed_assets"), subtitle = sbt("F4_fixed_assets"), x = NULL, y = "USD billions", colour = NULL, caption = cap("F4_fixed_assets")) +
    theme_cs + guides(colour = guide_legend(ncol = 2))
  save_png(p, F_DIR, "F4_fixed_assets_electric_investment", width = 11)

  dep_d <- obs[indicator_id == S4$share_detail_indicator & period == 2017]
  if (nrow(dep_d)) {
    dep_d <- dcast(dep_d, classification_code + classification_version ~ indicator_id, value.var = "value")
    dep_d[, `:=`(label = lab(classification_code, lab_det), own = classification_code %in% OWN, source_id = "cs_derived_bea_io", period = 2017L)]
    setnames(dep_d, "own", OWN_FLAG)
    setorderv(dep_d, S4$share_detail_indicator, -1, na.last = TRUE)
    wcsv(dep_d, F_DIR, S4$detail_csv)
    dd <- dep_d[get(OWN_FLAG) == FALSE & !is.na(get(S4$share_detail_indicator)) & !grepl("^S00", classification_code)][1:20]
    dd[, label := factor(substr(label, 1, 55), levels = rev(unique(substr(label, 1, 55))))]
    p <- ggplot(dd, aes(get(S4$share_detail_indicator), label)) + geom_col(fill = PAL[1], width = 0.75) +
      scale_x_continuous(labels = scales::percent) +
      labs(title = ttl("F4_detail"), subtitle = sbt("F4_detail"), x = "Share of commodity output", y = NULL, caption = cap("F4_detail")) +
      theme_cs + theme(axis.text.y = element_text(size = 7))
    save_png(p, F_DIR, "F4_dependence_on_grid_demand_detail_2017")
  } else say("F4: ", S4$share_detail_indicator, " not in cs_derived_bea_io (rerun fetch_bea_io_mne.R)")
} else stop("unknown F4 type: ", S4$type)

# F5 Rasmussen linkages
ras <- obs[grepl("^io_drv.rasmussen", indicator_id)]
ras[, level := ifelse(grepl("detail", indicator_id), "detail", "summary")]
ras[, direction := ifelse(grepl("backward", indicator_id), "backward", "forward")]
iomap <- rbind(fread(conc("relatedness_sectors_io.csv"), colClasses = list(character = "native_code")), extra_map("io"))
rd17 <- dcast(ras[level == "detail" & period == 2017], classification_code ~ direction, value.var = "value")
rd17 <- merge(rd17, iomap[, .(classification_code = native_code, sector_id)], by = "classification_code", all.x = TRUE)
rd17[, label := lab(classification_code, lab_det)]
rd17[, `:=`(source_id = "cs_derived_bea_io", indicator_id = "io_drv.rasmussen_backward_detail / io_drv.rasmussen_forward_detail", period = 2017L,
            classification = DET_CLASS)]
wcsv(rd17[order(-backward)], F_DIR, "F5_rasmussen_detail_2017")
rs_sec <- rd17[!is.na(sector_id), .(backward_mean = mean(backward), forward_mean = mean(forward), n_detail_industries = .N), by = sector_id]
wcsv(rs_sec[, note := "Unweighted mean of detail-industry indices within the sector"][order(-backward_mean)], F_DIR, "F5_rasmussen_by_sector_detail_2017")
OWN_GRP <- SF$f5_own_group
rd17[, grp := ifelse(classification_code %in% OWN, OWN_GRP,
              ifelse(!is.na(sector_id), "comparator sectors (relatedness list)", "all other detail industries"))]
hl <- rd17[grp != "all other detail industries"]
p <- ggplot(rd17, aes(backward, forward)) + geom_hline(yintercept = 1, colour = "#bbbbbb") + geom_vline(xintercept = 1, colour = "#bbbbbb") +
  geom_point(data = rd17[grp == "all other detail industries"], colour = "#d0d0d0", size = 1.2) +
  geom_point(data = hl, aes(colour = grp), size = 2.2) +
  ggrepel::geom_text_repel(data = hl[grp == OWN_GRP | backward > 1.25 | forward > 2], aes(label = substr(label, 1, 30)),
                           size = 2.4, max.overlaps = 30, colour = "#333333", segment.colour = "#999999") +
  scale_colour_manual(values = setNames(c(PAL[2], PAL[1]), c(OWN_GRP, "comparator sectors (relatedness list)"))) +
  scale_y_log10() +
  labs(title = ttl("F5_detail"),
       subtitle = "Index = 1 at the all-industry mean; forward on log scale",
       x = "Backward linkage (power of dispersion)", y = "Forward linkage (sensitivity of dispersion, log)", colour = NULL,
       caption = cap("F5_detail")) + theme_cs
save_png(p, F_DIR, "F5_rasmussen_detail_2017")
ras_s <- ras[level == "summary"]
ras_s[, label := lab(classification_code, lab_sum)]
wcsv(ras_s[, `:=`(source_id = "cs_derived_bea_io", classification = SUM_CLASS_API)][order(direction, classification_code, period)], F_DIR, "F5_rasmussen_summary_1997_2025")
cmp <- unlist(SF$f5_summary_codes)
pr5 <- ras_s[classification_code %in% cmp & direction == "backward"]
pr5[, code_lab := paste(classification_code, substr(label, 1, 32))]
p <- ggplot(pr5, aes(period, value, colour = code_lab)) + geom_hline(yintercept = 1, colour = "#bbbbbb") + geom_line(linewidth = 0.7) +
  scale_colour_manual(values = setNames(PAL, unique(pr5$code_lab[match(cmp, pr5$classification_code)]))) +
  labs(title = ttl("F5_summary"),
       x = NULL, y = "Backward linkage index (all-industry mean = 1)", colour = NULL, caption = cap("F5_summary")) +
  theme_cs + guides(colour = guide_legend(ncol = 3))
save_png(p, F_DIR, "F5_rasmussen_backward_summary")

# F6 industries sharing productive inputs with the focal groups (cosine of direct-requirement columns, detail 2017)
F6 <- SF$f6_focals
F6_IDS <- names(F6)
Aw <- cbind(A, cs_diag_networks_sector_columns(A, g_after, data.frame(sector_id = rep(F6_IDS, vapply(F6, function(f) length(unlist(f$codes)), 1L)),
                                                                       native_code = unlist(lapply(F6, function(f) unlist(f$codes))))))
Sx <- cs_cosine_rows(t(Aw))
sh <- rbindlist(lapply(F6_IDS, function(f) {
  v <- Sx[f, setdiff(colnames(Sx), c(F6_IDS, unlist(F6[[f]]$codes)))]
  data.table(focal = f, industry = names(v), cosine = as.numeric(v))[order(-cosine)][1:25]
}))
sh[, `:=`(label = lab(industry, lab_det), own = industry %in% OWN, source_id = DET, indicator_id = "direct_requirements_cxi (normalized)",
          classification = DET_CLASS, year = 2017L, note = "Cosine of commodity input vectors (domestic + imported); focal = output-weighted average of member columns; own member industries excluded")]
setnames(sh, "own", OWN_FLAG)
wcsv(sh, F_DIR, SF$f6_csv)
sh2 <- sh[, head(.SD, 15), by = focal]
sh2[, item := paste0(focal, "__", sprintf("%02d", 99 - seq_len(.N)), " ", substr(label, 1, 45)), by = focal]
sh2[, focal := vapply(focal, function(f) F6[[f]]$label, "")]
p <- ggplot(sh2, aes(cosine, item, fill = get(OWN_FLAG))) + geom_col(width = 0.75) + facet_wrap(~focal, scales = "free_y", labeller = strip_lab) +
  scale_y_discrete(labels = function(x) sub("^.*__\\d{2} ", "", x)) + scale_fill_manual(values = c(`TRUE` = PAL[2], `FALSE` = PAL[1]), labels = c(`TRUE` = SF$own_label, `FALSE` = "other industry")) +
  labs(title = ttl("F6"),
       subtitle = "Cosine similarity of direct-requirements columns (USD of each commodity per USD of output)",
       x = "Cosine similarity", y = NULL, fill = NULL, caption = cap("F6")) +
  theme_cs + theme(axis.text.y = element_text(size = 7))
save_png(p, F_DIR, SF$f6_png, width = if (length(F6) > 2) 13 else 10)

# E io_input_similarity (sector level)
stopifnot(all(iomap$native_code %in% colnames(A)), all(iomap$sector_id %in% sectors$sector_id))
AS <- cs_diag_networks_sector_columns(A, g_after, iomap)
S_io <- cs_cosine_rows(t(AS))
rel_io <- cs_diag_networks_relatedness_long(S_io, "io_input_similarity", nrow(AS),
  "Cosine of output-weighted direct-requirements columns (CxI after redefinitions, domestic + imported), BEA detail 2017 (2024 vintage); n_basis = commodity rows")
wcsv(rel_io, E_DIR, "io_input_similarity")

# =====================================================================================================
# E colocation (CBP county employment, 2012-2016, NAICS2012)
# =====================================================================================================
say("E: colocation")
cmap <- rbind(fread(conc("relatedness_sectors_colocation.csv"), colClasses = list(character = "native_code")), extra_map("colocation"))
cbp <- fread(cs_path(cfg, "observations", "census_cbp.csv.gz"),
             select = c("indicator_id", "geo_level", "geo_id", "classification_version", "classification_code", "period", "value", "status"),
             colClasses = list(character = "classification_code"))
cbp <- cbp[geo_level == "county" & indicator_id %in% c("census_cbp.employment", "census_cbp.establishments") & period %in% 2012:2016]
miss_cbp <- setdiff(cmap$native_code, cbp$classification_code)
if (length(miss_cbp)) say("colocation: no county CBP rows 2012-2016 for ", paste(miss_cbp, collapse = ", "))
emp <- cbp[indicator_id == "census_cbp.employment" & classification_code %in% cmap$native_code]
emp[, employment := ifelse(status == "withheld_disclosure", NA_real_, ifelse(status == "zero", 0, value))]
emp <- merge(emp, cmap[, .(classification_code = native_code, sector_id)], by = "classification_code")
# Universe: counties with an establishment in any of the spec's NAICS codes, 2012-2016 (null = any county code held)
UNIV <- unlist(SE$colocation_universe_naics)
if (!is.null(UNIV)) stopifnot(all(cmap$native_code %in% UNIV))
universe <- unique(if (is.null(UNIV)) cbp$geo_id else cbp[classification_code %in% UNIV, geo_id])
# county x sector x year: sum member codes (NA if any member withheld); absent row = no establishments = 0
sy <- emp[, .(employment = if (any(is.na(employment))) NA_real_ else sum(employment)), by = .(geo_id, sector_id, period)]
grid <- CJ(geo_id = universe, sector_id = unique(cmap$sector_id), period = 2012:2016)
sy <- merge(grid, sy, by = c("geo_id", "sector_id", "period"), all.x = TRUE)
sy[, status := ifelse(is.na(employment) & paste(geo_id, sector_id, period) %in% emp[, paste(geo_id, sector_id, period)], "withheld", "reported_or_zero")]
sy[status == "reported_or_zero" & is.na(employment), employment := 0]
cty <- sy[, .(employment = if (all(is.na(employment))) NA_real_ else mean(employment, na.rm = TRUE),
              years_withheld = sum(status == "withheld")), by = .(geo_id, sector_id)]
wh <- cty[, .(counties_in_universe = .N, counties_all_years_withheld = sum(is.na(employment)), counties_some_year_withheld = sum(years_withheld > 0),
              counties_positive_reported = sum(employment > 0, na.rm = TRUE)), by = sector_id]
wh2 <- sy[, .(sector_year_cells = .N, withheld_cells = sum(status == "withheld"), nonzero_reported_cells = sum(employment > 0, na.rm = TRUE)), by = sector_id]
wh <- merge(wh, wh2, by = "sector_id")
wh[, `:=`(source_id = "census_cbp", indicator_id = "census_cbp.employment", classification = "NAICS2012 (CBP 2012-2016)")]
wcsv(wh, E_DIR, "colocation_withheld_cells")
col <- cs_diag_networks_colocation(as.data.frame(cty[, .(geo_id, sector_id, employment)]), min_n = 20)
rel_col <- cs_diag_networks_relatedness_long(col$similarity, "colocation", col$n_common,
  "Pearson correlation of county employment shares, CBP 2012-2016 average (NAICS2012); withheld cells missing (not zero); n_basis = counties with non-missing values for both; pairs with < 20 such counties are NA")
wcsv(rel_col, E_DIR, "colocation")
# Supplementary sensitivity (not a method file): establishments, never withheld
est <- cbp[indicator_id == "census_cbp.establishments" & classification_code %in% cmap$native_code]
est <- merge(est, cmap[, .(classification_code = native_code, sector_id)], by = "classification_code")
est <- est[, .(employment = sum(value, na.rm = TRUE) / 5), by = .(geo_id, sector_id)]
est <- merge(CJ(geo_id = universe, sector_id = unique(cmap$sector_id)), est, by = c("geo_id", "sector_id"), all.x = TRUE)
est[is.na(employment), employment := 0]
ce <- cs_diag_networks_colocation(as.data.frame(est), min_n = 20)
dir.create(file.path(E_DIR, "supplementary"), showWarnings = FALSE)
wcsv(cs_diag_networks_relatedness_long(ce$similarity, "colocation_establishments_sensitivity", ce$n_common,
  "Sensitivity only (not a relatedness method file): correlation of county establishment-count shares, CBP 2012-2016 average"),
  file.path(E_DIR, "supplementary"), "colocation_establishments_sensitivity")

# mapping files for the methods (method-level coverage summary)
cov <- data.table(sector_id = sectors$sector_id)
cov[, `:=`(patent_coclassification = sector_id %in% rownames(S_cooc), patent_citation = sector_id %in% rownames(S_cit),
           io_input_similarity = sector_id %in% rownames(S_io), colocation = sector_id %in% rownames(col$similarity))]
wcsv(cov, E_DIR, "coverage_networks_methods")
say("D/F/E methods written")
}

# =====================================================================================================
# E agreement across all methods present now
# =====================================================================================================
say("E: agreement")
files <- list.files(E_DIR, pattern = "\\.csv$", full.names = TRUE)
files <- files[!basename(files) %in% c("agreement.csv", "agreement_focal_ranks.csv", "colocation_withheld_cells.csv", "coverage_networks_methods.csv")]
rel <- rbindlist(lapply(files, function(f) {
  d <- tryCatch(fread(f), error = function(e) NULL)
  if (is.null(d) || !all(c("sector_a", "sector_b", "similarity", "method") %in% names(d))) return(NULL)
  d[, .(sector_a = as.character(sector_a), sector_b = as.character(sector_b), similarity = as.numeric(similarity), method = as.character(method), file = basename(f))]
}), fill = TRUE)
sims <- lapply(split(rel, rel$method), function(d) cs_diag_networks_long_to_sim(as.data.frame(d)))
say("methods present: ", paste(names(sims), collapse = ", "))
focals <- unlist(SE$focals)
agr <- rbindlist(lapply(focals, function(f) cs_method_agreement(sims, f)))
expected <- c("occupational_composition", "onet_knowledge_profile")
present_occ <- grepl("^occupational_composition", basename(files)) | basename(files) == "onet_knowledge_profile.csv"
agr[, `:=`(methods_present = paste(names(sims), collapse = ";"),
           note = paste0("Spearman rank correlation of focal-to-comparator similarities over comparators present in both methods (n_common >= 4); ",
                         if (any(present_occ)) "occupational files present at run time" else "occupational_composition*/onet_knowledge_profile files absent at run time"))]
wcsv(agr, E_DIR, "agreement")
rk <- rbindlist(lapply(focals, function(f) cs_diag_networks_focal_ranks(sims, f)))
wcsv(rk, E_DIR, "agreement_focal_ranks")
rk[, sector_lab := ifelse(sector %in% names(sector_label), sector, sector)]
ord <- rk[, .(m = median(rank / n_ranked)), by = sector][order(-m), sector]
rk[, sector := factor(sector, levels = ord)]
meths <- sort(unique(rk$method))
shapes <- setNames(c(16, 17, 15, 18, 4, 8, 3, 1)[seq_along(meths)], meths)
p <- ggplot(rk, aes(rank, sector, colour = method, shape = method)) + geom_point(size = 2.6, alpha = 0.9, position = position_dodge(width = 0.5)) +
  facet_wrap(~focal) + scale_x_continuous(breaks = c(1, 5, 10, 15, 20, 25)) +
  scale_colour_manual(values = setNames(PAL[seq_along(meths)], meths)) + scale_shape_manual(values = shapes) +
  labs(title = "Rank of each comparator sector's similarity to the focal sector, by relatedness method",
       subtitle = "1 = most similar under that method; methods cover different sector sets, so ranks are out of different totals",
       x = "Rank (1 = most similar)", y = NULL, colour = "Method", shape = "Method", caption = cap("E_agreement")) +
  theme_cs + theme(axis.text.y = element_text(size = 7)) + guides(colour = guide_legend(nrow = 2))
save_png(p, E_DIR, "agreement_focal_ranks", width = if (length(focals) > 2) 13 else 10)
say("done")
