# Industrial Capability Space diagnostics: occupations.
#   Output C  outputs/capability_space/diagnostics/C_occupational_profile/ (tables, figures, README)
#   Output E  occupational relatedness methods in outputs/capability_space/diagnostics/E_relatedness/
#             (occupational_composition.csv, occupational_composition_acs.csv, onet_knowledge_profile.csv)
#   Scored capability -> occupation concordance: outputs/capability_space/tables/capability_concordances_scored.csv
# Inputs: observations/bls_oews, normalized/acs_pums_ind_occ, normalized/onet_db, concordances, ontology.
# Run from the repo root:  Rscript scripts/capability_space/diag_occupations.R [--technology=auto|grid]
#   --technology=<id> (default auto) reads config/capability_space/technologies/<id>/occupations.yml (industry,
#   occupation and sector lists, labels). auto writes to diagnostics/C_occupational_profile and E_relatedness;
#   other technologies write to diagnostics/<id>/C_occupational_profile and diagnostics/<id>/E_relatedness.
# Options (env): OPSI_CS_DIAG_NO_FETCH=1 skips the small BLS API pull of cross-industry detailed OEWS
#                employment used only for the transferability indicator (cached under data/raw).

source(file.path(local({
  fa <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  if (length(fa)) dirname(dirname(normalizePath(sub("^--file=", "", fa[1]), winslash = "/"))) else "scripts"
}), "utils", "capability_space_io.R"))
suppressPackageStartupMessages({ library(data.table); library(ggplot2) })
root <- cs_find_root()
cs_source_engine(root)
cfg <- cs_config(root)
tech <- cs_diag_occupations_parse_technology(commandArgs(TRUE))
spec <- cs_tech_spec(cfg, tech, "occupations")
if (is.null(spec)) stop("No spec config/capability_space/technologies/", tech, "/occupations.yml")
spec_problems <- cs_diag_occupations_spec_check(spec)
if (length(spec_problems)) stop("occupations spec for ", tech, ": ", paste(spec_problems, collapse = "; "))
tag <- spec$column_tag
tagn <- function(x) cs_diag_occupations_tag_names(x, tag)
message("technology: ", tech)

sub_dir <- if (nzchar(spec$output_subdir %||% "")) spec$output_subdir else character()
dir_c <- do.call(cs_path, c(list(cfg, "diagnostics"), as.list(sub_dir), list("C_occupational_profile")))
dir_e <- do.call(cs_path, c(list(cfg, "diagnostics"), as.list(sub_dir), list("E_relatedness")))
for (d in c(dir_c, dir_e, cs_path(cfg, "tables"))) dir.create(d, recursive = TRUE, showWarnings = FALSE)
wcsv <- function(x, dir, name) { fwrite(x, file.path(dir, name)); message("wrote ", name, " (", nrow(x), " rows)") }
save_png <- function(p, name) ggsave(file.path(dir_c, name), p, width = 10, height = 6, dpi = 150, bg = "white")
theme_cs <- theme_minimal(base_size = 11) + theme(plot.title = element_text(face = "bold", size = 12.5), plot.subtitle = element_text(size = 9.5), plot.title.position = "plot", plot.caption.position = "plot", plot.caption = element_text(size = 8, colour = "grey30", hjust = 0),
                                                  panel.grid.minor = element_blank(), legend.position = "bottom")
note_oews <- "Source: BLS OEWS May 2025 national industry-specific estimates (bls_oews, indicator oews.employment)."
note_acs <- "Source: Census ACS 1-year PUMS, OSI tabulation (acs_pums_ind_occ, indicator acs_indocc.employment)."
note_onet <- "O*NET 31.1 (onet_db, CC BY 4.0)."
major_lab <- as.data.table(cs_diag_occupations_major_labels())

# ======================================================================================================
# Load
# ======================================================================================================
oews <- fread(cs_path(cfg, "observations", "bls_oews.csv.gz"),
              select = c("indicator_id", "classification_code", "classification_version", "value", "status", "source_series_id", "quality_note"))
oews <- oews[indicator_id == "oews.employment"]
oews[, industry := substr(source_series_id, 12, 17)]
oews[, soc := classification_code]
oews[, title := trimws(sub(".*occupation [0-9]{2}-[0-9]{4} ?", "", quality_note))]
oews_ind <- fread(cs_path(cfg, "normalized", "bls_oews", "oews_industries.csv.gz"), colClasses = "character")
oews_cls_version <- oews$classification_version[1]

acs <- fread(cs_path(cfg, "normalized", "acs_pums_ind_occ", "ind_occ_cells.csv.gz"),
             colClasses = list(character = c("occp", "indp", "ind_version", "occ_version")),
             select = c("year", "occp", "indp", "employment", "sample_n", "ind_version", "occ_version", "indp_label", "occp_label"))
occ_conc <- fread(cs_path(cfg, "concordances", "acs_occ_soc.csv"), colClasses = "character")[!is.na(to_code) & to_code != ""]
sectors <- fread(cs_path(cfg, "concordances", "relatedness_sectors.csv"), colClasses = "character")

onet_dir <- cs_path(cfg, "normalized", "onet_db")
rd_onet <- function(f) fread(file.path(onet_dir, f), select = c("onetsoc_code", "element_id", "element_name", "scale_id", "data_value"))[scale_id == "IM"]
on_k <- rd_onet("knowledge.csv.gz"); on_es <- rd_onet("essential_skills.csv.gz"); on_ts <- rd_onet("transferable_skills.csv.gz")
on_wa <- rd_onet("work_activities.csv.gz")
jz <- fread(file.path(onet_dir, "job_zones.csv.gz"))
occ_titles <- fread(file.path(onet_dir, "occupation_data.csv.gz"), select = c("onetsoc_code", "title"))
cm <- fread(file.path(onet_dir, "content_model_reference.csv.gz"), select = c("element_id", "element_name"))
onet_soc_universe <- unique(substr(c(on_k$onetsoc_code, on_wa$onetsoc_code, jz$onetsoc_code), 1, 7))

# ACS OCCP -> SOC map per OCCP code-set version (2002->SOC2000, 2010/2012->SOC2010, 2018->SOC2018)
occ_map <- function(v) as.data.frame(occ_conc[from_version == v, .(from_code, to_code)])
match18 <- as.data.table(cs_diag_occupations_match_soc(occ_map("2018"), onet_soc_universe))
flags_by_occ <- function(v) {
  m <- occ_conc[from_version == v, .(from_code, to_code)]
  f <- as.data.table(cs_diag_occupations_flags(m$to_code))
  cbind(m, f[, -1])[, .(engineering = mean(engineering), stem = mean(stem), production = mean(production),
                        maintenance = mean(maintenance)), by = .(occ = from_code)]
}

mfg_codes <- function(x) x >= "1070" & x <= "3990"

# ======================================================================================================
# C1 OEWS SOC major-group composition (31 OEWS industries + cross-industry)
# ======================================================================================================
maj <- oews[grepl("^[0-9]{2}-0000$", soc)]
tot <- maj[soc == "00-0000", .(industry, total = value)]
maj <- merge(maj[soc != "00-0000", .(industry, major = substr(soc, 1, 2), soc, employment = value, status)], tot, by = "industry")
maj[, share := employment / total]
xref <- maj[industry == "000000", .(major, share_xind = share)]
maj <- merge(maj, xref, by = "major", all.x = TRUE)
maj[, lq_vs_cross_industry := share / share_xind]
maj <- merge(maj, oews_ind[, .(industry = oews_industry, naics, industry_label = label, tier)], by = "industry")
maj <- merge(maj, major_lab, by = "major", all.x = TRUE)
c1 <- maj[, .(source_id = "bls_oews", indicator_id = "oews.employment", classification_system = "SOC",
              classification_version = oews_cls_version, classification_code = soc, major_label,
              industry_system = "OEWS_industry", industry_code = industry, naics, industry_label, tier, period = "2025",
              employment, industry_total = total, share, share_cross_industry = share_xind, lq_vs_cross_industry,
              status = fifelse(is.na(employment), "not_published", "reported"))][order(industry_code, classification_code)]
wcsv(c1, dir_c, "C1_oews_major_group_composition.csv")

pl_ind <- c1[!grepl("^[0-9]{3}000$", industry_code) | industry_code == "325000"]
grp_keep <- c("51", "17", "49", "11", "13", "15", "53", "43")
pl <- pl_ind[, .(grp = fifelse(substr(classification_code, 1, 2) %in% grp_keep, major_label, "Other groups"), share, industry_code, industry_label, tier)]
pl <- pl[, .(share = sum(share, na.rm = TRUE)), by = .(industry_code, industry_label, tier, grp)]
resid <- pl[, .(share = max(0, 1 - sum(share))), by = .(industry_code, industry_label, tier)][, grp := "Not published (suppressed)"]
pl <- rbind(pl, resid)
short <- function(x, n) ifelse(nchar(x) > n, paste0(substr(x, 1, n - 1), "."), x)
pl[, lab := paste0(fifelse(industry_code %in% unlist(spec$c1$focal_industries), "> ", ""), short(sub("^OEWS aggregate: ", "", industry_label), 42), " (", industry_code, ")")]
ord <- pl[grp == "Production", .(lab, s = share)][order(s)]$lab
pl[, lab := factor(lab, levels = ord)]
grp_levels <- c(major_lab[major %in% grp_keep][match(grp_keep, major)]$major_label, "Other groups", "Not published (suppressed)")
pl[, grp := factor(grp, levels = grp_levels)]
p1 <- ggplot(pl, aes(share, lab, fill = grp)) + geom_col(width = 0.8) +
  scale_x_continuous(labels = scales::percent, expand = c(0, 0)) +
  scale_fill_manual(values = c("#1f4e79", "#c55a11", "#548235", "#7f6000", "#8064a2", "#5b9bd5", "#bf9000", "#d99694", "#bfbfbf", "#f2f2f2"), drop = FALSE) +
  labs(title = "Occupational composition by SOC major group, May 2025",
       subtitle = spec$c1$subtitle,
       x = "Share of industry employment (%)", y = NULL, fill = NULL,
       caption = paste0(note_oews, "\n", spec$c1$caption)) +
  theme_cs + theme(axis.text.y = element_text(size = 7.5), legend.text = element_text(size = 7.5)) + guides(fill = guide_legend(nrow = 2))
save_png(p1, "C1_oews_major_group_composition.png")

# ======================================================================================================
# C2 Selected detailed occupations (OEWS, 9 industries with detailed SOC)
# ======================================================================================================
det_inds <- unlist(spec$c2$industries)
sel <- unlist(spec$c2$occupations)
c2 <- oews[industry %in% det_inds & soc %in% c(sel, "00-0000"), .(industry, soc, value, status, title)]
c2t <- c2[soc == "00-0000", .(industry, total = value)]
c2 <- merge(c2[soc != "00-0000"], c2t, by = "industry")
grid <- CJ(industry = det_inds, soc = sel)
c2 <- merge(grid, c2, by = c("industry", "soc"), all.x = TRUE)
c2[, status := fifelse(is.na(status), "not_requested", fifelse(is.na(value), "not_published", "reported"))]
ttl <- oews[soc %in% sel & nzchar(title), .(title = title[1]), by = soc]
ttl <- rbind(ttl, data.table(soc = setdiff(sel, ttl$soc), title = occ_titles[match(paste0(setdiff(sel, ttl$soc), ".00"), onetsoc_code)]$title))
c2[, title := ttl$title[match(soc, ttl$soc)]]
c2[, title := sub(";.*$", "", title)]
c2[grepl("series returned no data", title) | is.na(title) | !nzchar(title), title := occ_titles$title[match(paste0(soc, ".00"), occ_titles$onetsoc_code)]]
for (k in names(spec$c2$title_overrides)) c2[soc == k, title := spec$c2$title_overrides[[k]]]
c2t2 <- oews[industry %in% det_inds & soc == "00-0000", .(industry, total2 = value)]
c2 <- merge(c2[, !"total"], c2t2, by = "industry")
c2[, share := value / total2]
c2 <- merge(c2, oews_ind[, .(industry = oews_industry, naics, industry_label = label)], by = "industry")
c2o <- c2[, .(source_id = "bls_oews", indicator_id = "oews.employment", classification_system = "SOC", classification_version = oews_cls_version,
              classification_code = soc, occupation_title = title, industry_system = "OEWS_industry", industry_code = industry, naics,
              industry_label, period = "2025", employment = value, industry_total = total2, share, status)][order(classification_code, industry_code)]
wcsv(c2o, dir_c, "C2_oews_selected_occupations.csv")
c2p <- copy(c2o)
c2p[, occ := factor(paste0(occupation_title, " (", classification_code, ")"), levels = rev(unique(paste0(c2o$occupation_title, " (", c2o$classification_code, ")"))))]
short_ind <- unlist(spec$c2$short_labels)
c2p[, ind := factor(paste0(short_ind[industry_code], "\n", industry_code), levels = paste0(short_ind[det_inds], "\n", det_inds))]
c2p[, lab := fifelse(status == "reported", sprintf("%.1f", 100 * share), fifelse(status == "not_published", "s", "-"))]
p2 <- ggplot(c2p, aes(ind, occ, fill = 100 * share)) + geom_tile(colour = "white") + geom_text(aes(label = lab), size = 2.4) +
  scale_fill_gradient(low = "#eef3f8", high = "#1f4e79", na.value = "grey92", trans = "sqrt", name = "% of industry employment") +
  labs(title = "Selected detailed occupations, % of industry employment, May 2025",
       subtitle = spec$c2$subtitle,
       x = NULL, y = NULL,
       caption = paste0(note_oews, "\n", spec$c2$caption)) +
  theme_cs + theme(axis.text.x = element_text(size = 7), axis.text.y = element_text(size = 7), legend.position = "bottom", legend.key.width = unit(1.2, "cm"), panel.grid = element_blank())
save_png(p2, "C2_oews_selected_occupations.png")

# ======================================================================================================
# C3 Intensities: engineering, STEM, production, maintenance
# ======================================================================================================
fl18 <- flags_by_occ("2018")
a2 <- acs[year %in% c(2023, 2024) & occp != "ALL"]
lab24 <- unique(acs[year == 2024 & occp == "ALL", .(indp, indp_label)], by = "indp")   # labels drift slightly between years (e.g. 2780)
a2 <- a2[, .(employment = sum(employment) / 2, sample_n = sum(sample_n)), by = .(indp, occp)]
a2[, indp_label := lab24$indp_label[match(indp, lab24$indp)]]
a2 <- rbind(a2, a2[mfg_codes(indp), .(employment = sum(employment), sample_n = sum(sample_n), indp = "MFG", indp_label = "All manufacturing (INDP 1070-3990)"), by = occp])
a2f <- merge(a2, fl18, by.x = "occp", by.y = "occ", all.x = TRUE)
c3a <- a2f[, .(total = sum(employment), unmapped = sum(employment[is.na(engineering)]),
               engineering = sum(employment * engineering, na.rm = TRUE), stem = sum(employment * stem, na.rm = TRUE),
               production = sum(employment * production, na.rm = TRUE), maintenance = sum(employment * maintenance, na.rm = TRUE),
               sample_n = sum(sample_n)), by = .(indp, indp_label)]
c3a <- melt(c3a, id.vars = c("indp", "indp_label", "total", "unmapped", "sample_n"), variable.name = "metric", value.name = "numerator")
c3a <- c3a[, .(source_id = "acs_pums_ind_occ", indicator_id = "acs_indocc.employment", classification_system = "ACS_OCC",
               classification_version = "OCC2018 via acs_occ_soc.csv -> SOC 2018", industry_system = "ACS_INDP", industry_version = "2022",
               industry_code = indp, industry_label = indp_label, period = "2023-2024 (mean of two survey years)", metric = as.character(metric),
               value = numerator / total, numerator, denominator = total, unmapped_share = unmapped / total, sample_n,
               note = "OCCP codes mapping to several SOC codes are flagged fractionally")]
c3b <- c1[, .(stem_core = sum(share[substr(classification_code, 1, 2) %in% c("15", "17", "19")]),
              architecture_engineering_major = share[classification_code == "17-0000"],
              production = share[classification_code == "51-0000"], maintenance = share[classification_code == "49-0000"]),
          by = .(industry_code, industry_label)]
c3b <- melt(c3b, id.vars = c("industry_code", "industry_label"), variable.name = "metric")
eng_det <- as.data.table(cs_diag_occupations_oews_broad(as.data.frame(oews[industry %in% det_inds, .(industry, soc, value)])))
eng_det <- eng_det[grepl("^17-[23]", broad), .(value = sum(value, na.rm = TRUE)), by = .(industry_code = industry)]
eng_det <- merge(eng_det, tot[, .(industry_code = industry, total)], by = "industry_code")
eng_det <- eng_det[, .(industry_code, metric = "engineering_published_detail", value = value / total)]
eng_det[, industry_label := oews_ind$label[match(industry_code, oews_ind$oews_industry)]]
c3b <- rbind(c3b, eng_det)
c3b <- c3b[, .(source_id = "bls_oews", indicator_id = "oews.employment", classification_system = "SOC", classification_version = oews_cls_version,
               industry_system = "OEWS_industry", industry_version = "NAICS 2022 (OEWS)", industry_code, industry_label, period = "2025",
               metric = as.character(metric), value, numerator = NA_real_, denominator = NA_real_, unmapped_share = NA_real_, sample_n = NA_integer_,
               note = fifelse(metric == "stem_core", "SOC major groups 15+17+19 (incl. social scientists; excludes STEM managers)",
                      fifelse(metric == "engineering_published_detail", "Sum of published 17-2xxx/17-3xxx broad groups; suppressed cells omitted (lower bound)",
                      fifelse(is.na(value), "major group not published", "SOC major group share"))))]
c3 <- rbind(c3a, c3b)
wcsv(c3, dir_c, "C3_occupational_intensities.csv")

adv <- unlist(spec$c3$industries)
p3d <- c3a[industry_code %in% adv & metric %in% c("engineering", "stem", "production", "maintenance")]
p3d[, lab := paste0(short(sub("^MFG-", "", industry_label), 48), " (", industry_code, ")")]
p3d[, lab := factor(lab, levels = p3d[metric == "engineering"][order(value)]$lab)]
hl <- rbindlist(lapply(spec$c3$highlight, as.data.table))
p3d[, grp := fifelse(industry_code %in% hl$indp, hl$label[match(industry_code, hl$indp)], spec$c3$comparator$label)]
p3d[, metric := factor(metric, levels = c("engineering", "stem", "production", "maintenance"),
                       labels = c("Engineering\n(SOC 17-2, 17-3)", "STEM\n(see README)", "Production\n(SOC 51)", "Maintenance & repair\n(SOC 49)"))]
p3 <- ggplot(p3d, aes(value, lab, colour = grp)) + geom_segment(aes(x = 0, xend = value, yend = lab), colour = "grey80") + geom_point(size = 2) +
  facet_wrap(~metric, nrow = 1, scales = "free_x") + scale_x_continuous(labels = scales::percent_format(accuracy = 1)) +
  scale_colour_manual(values = setNames(c(hl$colour, spec$c3$comparator$colour), c(hl$label, spec$c3$comparator$label))) +
  labs(title = spec$c3$title,
       subtitle = "Share of employed persons by occupation category (ACS industries; ordered by engineering share)",
       x = "Share of industry employment (%)", y = NULL, colour = NULL,
       caption = paste0(note_acs, "\n", spec$c3$caption)) +
  theme_cs + theme(axis.text.y = element_text(size = 7), strip.text = element_text(size = 8))
save_png(p3, "C3_occupational_intensities.png")

# ======================================================================================================
# C4 Occupational specialization: location quotients, focal INDP (auto 3570; grid proxy 3490) vs all manufacturing (ACS)
# ======================================================================================================
focal_indp <- spec$c4$focal_indp
au <- a2[indp == focal_indp, .(occp, emp_focal = employment, n_focal = sample_n)]
mf <- a2[indp == "MFG", .(occp, emp_mfg = employment, n_mfg = sample_n)]
c4 <- merge(mf, au, by = "occp", all.x = TRUE)
c4[is.na(emp_focal), `:=`(emp_focal = 0, n_focal = 0L)]   # no sample persons in the focal industry for this occupation: an estimate of zero, not missing
tot_focal <- sum(c4$emp_focal); tot_mfg <- sum(c4$emp_mfg)
c4[, lq := cs_diag_occupations_lq(emp_focal, tot_focal, emp_mfg, tot_mfg)]
labs18 <- unique(acs[occ_version == "2018" & occp != "ALL", .(occp, occp_label)], by = "occp")
c4 <- merge(c4, labs18, by = "occp", all.x = TRUE)
socs18 <- occ_conc[from_version == "2018", .(soc2018 = paste(unique(to_code), collapse = ";")), by = .(occp = from_code)]
c4 <- merge(c4, socs18, by = "occp", all.x = TRUE)
c4o <- c4[, .(source_id = "acs_pums_ind_occ", indicator_id = "acs_indocc.employment", classification_system = "ACS_OCC", classification_version = "OCC2018",
              classification_code = occp, occupation_label = occp_label, soc2018, industry_code = focal_indp, reference = "All manufacturing (INDP 1070-3990)",
              period = "2023-2024 (mean)", emp_focal, share_focal = emp_focal / tot_focal, emp_mfg, share_mfg = emp_mfg / tot_mfg, lq,
              sample_n_focal = n_focal, quality = fifelse(n_focal >= 30, "ok", "caution_n_lt_30"))][order(-lq)]
p4d <- c4o[sample_n_focal >= spec$c4$min_sample & emp_focal >= spec$c4$min_employment][order(-lq)][1:25]
setnames(c4o, tagn(names(c4o)))
wcsv(c4o, dir_c, paste0(spec$c4$file, ".csv"))
p4d[, lab := factor(paste0(sub("^[A-Z]{3}-", "", occupation_label), " (", classification_code, ")"), levels = rev(paste0(sub("^[A-Z]{3}-", "", occupation_label), " (", classification_code, ")")))]
p4 <- ggplot(p4d, aes(lq, lab)) + geom_col(fill = "#1f4e79", width = 0.7) + geom_vline(xintercept = 1, linetype = "dashed") +
  geom_text(aes(label = sprintf("%s k", format(round(emp_focal / 1000, 1), nsmall = 1))), hjust = -0.15, size = 2.6) +
  scale_x_continuous(expand = expansion(mult = c(0, 0.12))) +
  labs(title = spec$c4$title,
       subtitle = spec$c4$subtitle,
       x = "Location quotient (1 = same share as all manufacturing)", y = NULL,
       caption = paste0(note_acs, "\n", spec$c4$caption)) +
  theme_cs + theme(axis.text.y = element_text(size = 7.5))
save_png(p4, paste0(spec$c4$file, ".png"))

# ======================================================================================================
# C5 Technical knowledge concentration and job zone (employment-weighted O*NET)
# ======================================================================================================
k_names <- c("Engineering and Technology", "Mechanical", "Computers and Electronics", "Chemistry", "Production and Processing", "Physics")
k_res <- as.data.table(cs_diag_occupations_resolve(k_names, as.data.frame(cm), "2.C."))
stopifnot(!anyNA(k_res$element_id))
onet_k6 <- as.data.frame(on_k[element_id %in% k_res$element_id, .(onetsoc_code, element_id, scale_id, data_value)])
onet_jz <- as.data.frame(jz[, .(onetsoc_code, element_id = "job_zone", scale_id = "JZ", data_value = job_zone)])
profile_run <- function(emp_occ, match) {   # emp_occ: industry, occ, employment
  sp <- cs_diag_occupations_split_to_soc(as.data.frame(emp_occ), as.data.frame(match))
  pk <- cs_industry_profiles(sp$emp, onet_k6, "IM")
  pj <- cs_industry_profiles(sp$emp, onet_jz, "JZ")
  list(profile = rbind(pk, pj), coverage = sp$coverage)
}
r_acs <- profile_run(a2[, .(industry = indp, occ = occp, employment)], match18)
# OEWS: non-overlapping broad groups, matched to O*NET SOC by broad prefix
ob <- as.data.table(cs_diag_occupations_oews_broad(as.data.frame(oews[industry %in% det_inds, .(industry, soc, value)])))
match_ob <- as.data.table(cs_diag_occupations_match_soc(data.frame(from_code = unique(ob$broad), to_code = unique(ob$broad)), onet_soc_universe))
r_oews <- profile_run(ob[!is.na(value), .(industry, occ = broad, employment = value)], match_ob)
oews_cov <- merge(r_oews$coverage, tot[, .(industry, total)], by = "industry")  # coverage vs all-occupation total
el_lab <- rbind(k_res[, .(element_id, element_name = name)], data.table(element_id = "job_zone", element_name = "Job zone (1-5)"))
c5a <- merge(as.data.table(r_acs$profile), as.data.table(r_acs$coverage), by = "industry")
c5a <- c5a[, .(source_id = "acs_pums_ind_occ+onet_db", indicator_id = fifelse(element_id == "job_zone", "onet.job_zone", "onet.knowledge_importance"),
               weight_indicator = "acs_indocc.employment", classification_system = "ONET_SOC", classification_version = "O*NET 31.1",
               element_id, industry_system = "ACS_INDP", industry_code = industry, period = "2023-2024 employment weights",
               value = profile, coverage_employment_share = coverage)]
c5b <- merge(as.data.table(r_oews$profile), oews_cov, by = "industry")
c5b <- c5b[, .(source_id = "bls_oews+onet_db", indicator_id = fifelse(element_id == "job_zone", "onet.job_zone", "onet.knowledge_importance"),
               weight_indicator = "oews.employment", classification_system = "ONET_SOC", classification_version = "O*NET 31.1",
               element_id, industry_system = "OEWS_industry", industry_code = industry, period = "2025 employment weights",
               value = profile, coverage_employment_share = emp_matched / total)]
c5 <- rbind(c5a, c5b)
c5 <- merge(c5, el_lab, by = "element_id")
c5[, industry_label := fifelse(industry_system == "ACS_INDP", a2$indp_label[match(industry_code, a2$indp)], oews_ind$label[match(industry_code, oews_ind$oews_industry)])]
setcolorder(c5, c("source_id", "indicator_id", "weight_indicator", "classification_system", "classification_version", "element_id", "element_name",
                  "industry_system", "industry_code", "industry_label"))
wcsv(c5[order(industry_system, element_id, -value)], dir_c, "C5_knowledge_concentration_job_zone.csv")
p5d <- c5[industry_system == "ACS_INDP" & industry_code %in% adv]
jzl <- p5d[element_id == "job_zone", .(industry_code, jz = value)]
p5d <- merge(p5d[element_id != "job_zone"], jzl, by = "industry_code")
p5d[, lab := sprintf("%s (%s) | JZ %.2f", short(sub("^MFG-", "", industry_label), 38), industry_code, jz)]
p5d[, lab := factor(lab, levels = unique(p5d[element_name == "Engineering and Technology"][order(value)]$lab))]
p5d[, element_name := factor(element_name, levels = k_names)]
p5 <- ggplot(p5d, aes(element_name, lab, fill = value)) + geom_tile(colour = "white") + geom_text(aes(label = sprintf("%.2f", value)), size = 2.5) +
  scale_fill_gradient(low = "#fff7ec", high = "#b35806", name = "Importance (1-5)") +
  scale_x_discrete(labels = function(x) gsub(" and ", "\nand ", x)) +
  labs(title = "Employment-weighted O*NET knowledge importance by industry",
       subtitle = "Mean importance (1-5) over the industry's occupations, 2023-2024 ACS weights; JZ = weighted O*NET job zone (ordinal 1-5)",
       x = NULL, y = NULL, caption = paste0(note_acs, " ", note_onet, "\n", spec$c5$caption)) +
  theme_cs + theme(axis.text.y = element_text(size = 7), axis.text.x = element_text(size = 8), legend.position = "right", panel.grid = element_blank())
save_png(p5, "C5_knowledge_concentration.png")

# ======================================================================================================
# C6 Historical change, ACS 2005-2024, within constant-code windows and at SOC major-group level
# ======================================================================================================
win <- data.table(occ_version = c("2002", "2010", "2012", "2018"),
                  window = c("OCC2002/SOC2000 (2005-2008)", "OCC2010/SOC2010 (2010)", "OCC2012/SOC2010 (2012-2017)", "OCC2018/SOC2018 (2019-2024)"))
# Fixed INDP codes, present in every code set 2002-2022 (labels change: 3390 is 'electronic components
# n.e.c.' before 2023 and 'semiconductor ... other electronic component' from 2023; 3580+3590 = aerospace).
hist_inds <- function(y) as.data.table(cs_diag_occupations_hist_groups(spec$c6$groups, acs[year == y]$indp, y))
hi <- rbindlist(lapply(sort(unique(acs$year)), hist_inds))
ah <- merge(acs[occp != "ALL"], hi, by = c("year", "indp"), allow.cartesian = TRUE)
ah <- ah[, .(employment = sum(employment), sample_n = sum(sample_n), indp_codes = paste(sort(unique(indp)), collapse = ";")), by = .(year, group, occp, occ_version, ind_version)]
alloc <- rbindlist(lapply(win$occ_version, function(v) as.data.table(cs_diag_occupations_major_alloc(occ_map(v)))[, occ_version := v]))
flg <- rbindlist(lapply(win$occ_version, function(v) flags_by_occ(v)[, occ_version := v]))
hm <- merge(ah, alloc, by.x = c("occp", "occ_version"), by.y = c("from_code", "occ_version"), all.x = TRUE, allow.cartesian = TRUE)
hm[is.na(major), `:=`(major = "unmapped", weight = 1, allocation = "unmapped")]
hmaj <- hm[, .(employment = sum(employment * weight), split_employment = sum(employment * weight * (allocation == "split"))), by = .(year, group, occ_version, ind_version, major)]
htot <- ah[, .(total = sum(employment), sample_n = sum(sample_n), indp_codes = indp_codes[1]), by = .(year, group)]
hmaj <- merge(hmaj, htot, by = c("year", "group"))
hmaj[, share := employment / total]
hf <- merge(ah, flg, by.x = c("occp", "occ_version"), by.y = c("occ", "occ_version"), all.x = TRUE)
hcat <- hf[, .(engineering = sum(employment * engineering, na.rm = TRUE), stem = sum(employment * stem, na.rm = TRUE),
               production = sum(employment * production, na.rm = TRUE), maintenance = sum(employment * maintenance, na.rm = TRUE),
               unmapped = sum(employment[is.na(engineering)]), total = sum(employment)), by = .(year, group, occ_version, ind_version)]
hcat <- melt(hcat, id.vars = c("year", "group", "occ_version", "ind_version", "total", "unmapped"), variable.name = "metric", value.name = "employment")
hcat[, share := employment / total]
c6 <- rbind(hmaj[, .(year, group, indp_codes, occ_version, ind_version, measure = "soc_major_group", category = major, employment, total, share,
                     split_share = split_employment / total, unmapped_share = NA_real_)],
            hcat[, .(year, group, indp_codes = htot$indp_codes[match(paste(year, group), paste(htot$year, htot$group))], occ_version, ind_version,
                     measure = "occupation_category", category = as.character(metric), employment, total, share, split_share = NA_real_, unmapped_share = unmapped / total)])
c6 <- merge(c6, win, by = "occ_version")
c6 <- c6[, .(source_id = "acs_pums_ind_occ", indicator_id = "acs_indocc.employment", classification_system = "ACS_OCC -> SOC (acs_occ_soc.csv)",
             classification_version = paste0("OCC", occ_version), code_window = window, industry_system = "ACS_INDP", industry_version = ind_version,
             industry_group = group, industry_codes = indp_codes, period = as.character(year), measure, category, employment, total, share, split_share, unmapped_share)][order(industry_group, measure, category, period)]
wcsv(c6, dir_c, "C6_acs_occupational_structure_history.csv")

brk <- c(2009, 2011, 2018)
p6d <- c6[industry_group == spec$c6$focal_group & measure == "soc_major_group" & category %in% c("51", "17", "49", "11", "13", "53", "15", "43")]
p6d <- merge(p6d, major_lab, by.x = "category", by.y = "major")
p6d[, year := as.integer(period)]
p6 <- ggplot(p6d, aes(year, share, colour = major_label, group = interaction(major_label, code_window))) +
  geom_vline(xintercept = brk, linetype = "dotted", colour = "grey50") + geom_line() + geom_point(size = 1.5) +
  scale_y_continuous(labels = scales::percent_format(accuracy = 1)) + scale_x_continuous(breaks = sort(unique(p6d$year))) +
  scale_colour_brewer(palette = "Dark2") +
  annotate("text", x = brk, y = max(p6d$share), label = c("OCC 2010", "OCC 2012", "OCC 2018"), hjust = -0.05, size = 2.7, colour = "grey40") +
  labs(title = spec$c6$title_major,
       subtitle = "Share of employed persons by SOC major group; lines are broken at occupation-code revisions (compare within windows)",
       x = "ACS survey year", y = "Share of industry employment (%)", colour = NULL,
       caption = paste0(note_acs, "\n", spec$c6$caption_major)) +
  theme_cs + guides(colour = guide_legend(nrow = 2))
save_png(p6, paste0(spec$c6$file_major, ".png"))
p6e <- c6[measure == "occupation_category" & category %in% c("engineering", "production")]
p6e[, year := as.integer(period)]
p6e[, category := factor(category, levels = c("engineering", "production"), labels = c("Engineering (SOC 17-2, 17-3)", "Production (SOC 51)"))]
p6b <- ggplot(p6e, aes(year, share, colour = industry_group, group = interaction(industry_group, code_window))) +
  geom_vline(xintercept = brk, linetype = "dotted", colour = "grey50") + geom_line() + geom_point(size = 1.3) +
  facet_wrap(~category, scales = "free_y") + scale_y_continuous(labels = scales::percent_format(accuracy = 1)) +
  scale_colour_manual(values = setNames(vapply(spec$c6$groups, `[[`, "", "colour"), vapply(spec$c6$groups, `[[`, "", "group"))) +
  labs(title = spec$c6$title_categories,
       subtitle = "ACS industries; lines broken at occupation-code revisions (2010, 2012, 2018); dotted lines mark the breaks",
       x = "ACS survey year", y = "Share of industry employment (%)", colour = NULL,
       caption = paste0(note_acs, "\n", spec$c6$caption_categories)) +
  theme_cs + guides(colour = guide_legend(nrow = 2))
save_png(p6b, "C6b_engineering_production_history.png")

# ======================================================================================================
# E Occupational relatedness methods
# ======================================================================================================
sec_long <- function(s, method, n_basis, map, extra_note = "") {
  d <- as.data.table(cs_similarity_long(s, method, upper_only = FALSE))
  setnames(d, c("a", "b"), c("sector_a", "sector_b"))
  key_a <- map[, .(codes = paste(sort(native_code), collapse = "+")), by = sector_id]
  d[, same := key_a$codes[match(sector_a, key_a$sector_id)] == key_a$codes[match(sector_b, key_a$sector_id)]]
  d <- d[same == FALSE]
  shv <- unlist(spec$relatedness$shared_vector_sectors)
  shared <- function(x) fifelse(x %in% shv & any(duplicated(map[sector_id %in% shv]$native_code)),
                                spec$relatedness$shared_vector_note, "")
  d[, note := paste0(extra_note, shared(sector_a), shared(sector_b))]
  d[, .(sector_a, sector_b, similarity = round(similarity, 6), method, n_basis, note)][order(sector_a, -similarity)]
}
# (1a) OEWS detailed
m_oews <- fread(cs_path(cfg, "concordances", "relatedness_sectors_occupational_composition.csv"), colClasses = "character")
e9 <- oews[industry %in% m_oews$native_code, .(industry, soc, value)]
req9 <- oews[industry %in% m_oews$native_code, .(industry, soc)]
vec <- as.data.table(cs_diag_occupations_oews_vectors(as.data.frame(e9), as.data.frame(req9)))
nb_oews <- uniqueN(vec$dim)
vec[, sector_id := m_oews$sector_id[match(industry, m_oews$native_code)]]
S_oews <- cs_cosine_rows(cs_long_to_matrix(vec, "sector_id", "dim", "share"))
unpub <- unique(vec[, .(sector_id, n_unpublished)])
e1 <- sec_long(S_oews, "occupational_composition", nb_oews, m_oews,
               sprintf("OEWS May 2025 shares over %d SOC broad groups common to all requested industries + major-group residuals; unpublished cells = 0", nb_oews))
wcsv(e1, dir_e, "occupational_composition.csv")
# (1b) ACS 2023 INDP x OCCP
m_acs <- fread(cs_path(cfg, "concordances", "relatedness_sectors_occupational_composition_acs.csv"), colClasses = "character")
a23 <- acs[year == 2023 & occp != "ALL", .(native_code = indp, occ = occp, employment)]
sv <- as.data.table(cs_diag_occupations_to_sectors(as.data.frame(a23), as.data.frame(m_acs)))
M_acs <- cs_row_shares(cs_long_to_matrix(sv, "sector_id", "occ", "employment"))
nb_acs <- sum(colSums(M_acs) > 0)
S_acs <- cs_cosine_rows(M_acs)
e2 <- sec_long(S_acs, "occupational_composition_acs", nb_acs, m_acs, sprintf("ACS 2023 PUMS shares over %d OCCP 2018 codes (INDP 2022 codes)", nb_acs))
wcsv(e2, dir_e, "occupational_composition_acs.csv")
# (2) O*NET knowledge + skills + work-activity profiles, ACS 2023 employment weights
m_on <- fread(cs_path(cfg, "concordances", "relatedness_sectors_onet_knowledge_profile.csv"), colClasses = "character")
sv2 <- as.data.table(cs_diag_occupations_to_sectors(as.data.frame(a23), as.data.frame(m_on)))
onet_prof <- as.data.frame(rbind(on_k, on_es, on_ts, on_wa)[, .(onetsoc_code, element_id, scale_id, data_value)])
sp2 <- cs_diag_occupations_split_to_soc(as.data.frame(sv2[, .(industry = sector_id, occ, employment)]), as.data.frame(match18))
prof <- as.data.table(cs_industry_profiles(sp2$emp, onet_prof, "IM"))
P <- cs_long_to_matrix(prof, "industry", "element_id", "profile", fill_zero = FALSE)
S_on <- cs_diag_occupations_profile_similarity(P)
nb_on <- attr(S_on, "n_basis")
e3 <- sec_long(S_on, "onet_knowledge_profile", nb_on, m_on,
               sprintf("ACS 2023 employment-weighted O*NET 31.1 importance (IM) over %d elements (knowledge 2.C, skills 2.A/2.B, work activities 4.A); each element z-scored across the %d sectors, then cosine; min employment coverage %.3f",
                       nb_on, nrow(P), min(sp2$coverage$coverage)))
wcsv(e3, dir_e, "onet_knowledge_profile.csv")
wcsv(prof[, .(sector_id = industry, element_id, element_name = cm$element_name[match(element_id, cm$element_id)], profile_importance = profile,
              source_id = "acs_pums_ind_occ+onet_db", indicator_id = "onet.*_importance weighted by acs_indocc.employment", period = "2023")],
     dir_c, "E_onet_sector_profiles.csv")
# Agreement of the focal sector's similarity ranking across methods; sectors sharing one ACS vector are reduced to
# one (the focal, or the spec's shared_keep), since duplicated vectors would inflate rank agreement.
drop_auto <- function(S, f) cs_diag_occupations_drop_shared(S, f, unlist(spec$relatedness$shared_vector_sectors), spec$relatedness$shared_keep)
agree <- rbindlist(lapply(unlist(spec$relatedness$agreement_focals), function(f) as.data.table(cs_method_agreement(
  list(occupational_composition = drop_auto(S_oews, f), occupational_composition_acs = drop_auto(S_acs, f), onet_knowledge_profile = drop_auto(S_on, f)), f))))
wcsv(agree, dir_e, "occupations_method_agreement.csv")

cf <- spec$relatedness$chart_focal
p7d <- rbind(e1[sector_a == cf], e2[sector_a == cf], e3[sector_a == cf])
p7d <- p7d[!sector_b %in% unlist(spec$relatedness$chart_drop_in_acs) | method == "occupational_composition"]
p7d[, sector_b := factor(sector_b, levels = rev(sort(unique(sector_b))))]
p7 <- ggplot(p7d, aes(similarity, sector_b)) + geom_point(colour = "#1f4e79", size = 2) +
  facet_wrap(~method, nrow = 1, scales = "free_x") +
  labs(title = spec$relatedness$chart_title,
       subtitle = spec$relatedness$chart_subtitle,
       x = "Similarity (method-specific scale)", y = NULL,
       caption = spec$relatedness$chart_caption) +
  theme_cs + theme(axis.text.y = element_text(size = 7.5))
save_png(p7, paste0(spec$relatedness$chart_file, ".png"))

# ======================================================================================================
# Scored capability -> occupation concordance and validation
# ======================================================================================================
caps <- yaml::read_yaml(cs_path(cfg, "ontology", "capabilities.yml"))$capabilities
res_rows <- rbindlist(lapply(caps, function(cp) {
  k <- cs_diag_occupations_resolve(unlist(cp$knowledge), as.data.frame(cm), "2.C.")
  s <- cs_diag_occupations_resolve(unlist(cp$skills), as.data.frame(cm), c("2.A.", "2.B."))
  rbind(if (nrow(k)) data.table(capability_id = cp$id, field = "knowledge", k),
        if (nrow(s)) data.table(capability_id = cp$id, field = "skills", s))
}))
unresolved <- res_rows[is.na(element_id)]
cap_el <- unique(res_rows[!is.na(element_id), .(capability_id, element_id)])
onet_cap <- as.data.frame(rbind(on_k, on_es, on_ts)[, .(onetsoc_code, element_id, scale_id, data_value)])
sc <- as.data.table(cs_capability_occupation_scores(onet_cap, as.data.frame(cap_el), top_n = 15))
sc[, code_label := occ_titles$title[match(onetsoc_code, occ_titles$onetsoc_code)]]
conc <- sc[, .(capability_id, system = "ONET_SOC", version = "O*NET 31.1", code = onetsoc_code, code_label, mapping_quality = "inferred",
               method = "onet_profile_zscore", score = round(score, 4), note = sprintf("rank %d of 15; n_elements %d", rank, n_elements))]
if (isTRUE(spec$write_scored_concordance)) wcsv(conc, cs_path(cfg, "tables"), "capability_concordances_scored.csv")

alls <- as.data.table(cs_diag_occupations_all_scores(onet_cap, as.data.frame(cap_el)))
alls[, soc := substr(onetsoc_code, 1, 7)]
alls_soc <- alls[, .(score = max(score), pct_rank = max(pct_rank)), by = .(capability_id, soc)]
cur <- rbindlist(lapply(caps, function(cp) if (length(cp$soc)) data.table(capability_id = cp$id, soc = unlist(cp$soc))))
val <- as.data.table(cs_diag_occupations_validation(as.data.frame(sc[, .(capability_id, soc = substr(onetsoc_code, 1, 7), score, rank)]),
                                                    as.data.frame(cur), as.data.frame(alls_soc)))
val[, capability_name := vapply(capability_id, function(i) caps[[which(vapply(caps, `[[`, "", "id") == i)]]$name, "")]
val[, n_elements := cap_el[, .N, by = capability_id]$N[match(capability_id, cap_el[, .N, by = capability_id]$capability_id)]]
val[, `:=`(source_id = "onet_db", indicator_id = "onet.knowledge_importance+onet.essential_skills_importance+onet.transferable_skills_importance",
           classification_system = "SOC", classification_version = "SOC 2018 (O*NET-SOC 2019 truncated)")]

# Capabilities in scope for validation and C8: every capability (auto) or those named in an activities file (grid)
scope_caps <- if (is.list(spec$capability_scope) && !is.null(spec$capability_scope$activities_file)) {
  cs_diag_occupations_activity_capabilities(yaml::read_yaml(cs_path(cfg, "mappings", spec$capability_scope$activities_file)))
} else unique(vapply(caps, `[[`, "", "id"))
scope_caps <- setdiff(scope_caps, unlist(cfg$technologies[[tech]]$exclude_capabilities))
message("capabilities in scope: ", length(scope_caps))
val <- val[capability_id %in% scope_caps]

# Transferability: cross-industry detailed OEWS employment for the scored occupations (small cached API pull)
top_soc <- unique(sc[capability_id %in% scope_caps, .(capability_id, soc = substr(onetsoc_code, 1, 7))])
need <- sort(unique(top_soc$soc))
focal <- unlist(spec$c8$focal_industries)
xfile <- file.path(dir_c, "oews_cross_industry_detailed_for_transferability.csv")
fetch_ok <- FALSE
if (Sys.getenv("OPSI_CS_DIAG_NO_FETCH", "") != "1") {
  key <- tryCatch(cs_key(cfg, "bls", required = FALSE), error = function(e) "")
  if (nzchar(key)) {
    req_auto <- oews[industry %in% focal, .(industry, soc)]
    ids <- c(cs_occupations_oews_series_id("000000", need, "01"),
             unlist(lapply(focal, function(i) cs_occupations_oews_series_id(i, setdiff(need, req_auto[industry == i]$soc), "01"))))
    got <- list()
    for (b in cs_occupations_batches(sort(unique(ids)), 50)) {
      fname <- sprintf("oews_diagocc_%s.json", substr(digest::digest(paste(b, collapse = ","), algo = "sha1"), 1, 12))
      p <- tryCatch(cs_download(cfg, "bls_oews", "https://api.bls.gov/publicAPI/v2/timeseries/data/", fname,
                                headers = c("Content-Type" = "application/json"), body = cs_occupations_bls_body(b, key, 2025, 2025)),
                    error = function(e) NA_character_)
      if (is.na(p)) next
      r <- jsonlite::fromJSON(p, simplifyVector = FALSE)
      if (!identical(r$status, "REQUEST_SUCCEEDED")) { cs_log(cfg, "bls_oews", paste("diag_occupations: API status", r$status)); unlink(p); next }
      got[[length(got) + 1]] <- cs_occupations_parse_bls(r)
    }
    if (length(got)) {
      g <- as.data.table(do.call(rbind, got))
      g[, `:=`(industry = substr(series_id, 12, 17), soc = cs_occupations_soc_dash(substr(series_id, 18, 23)),
               value = suppressWarnings(as.numeric(gsub(",", "", value_raw))))]
      g <- g[is.na(year) | year == "2025"]
      fwrite(g[, .(source_id = "bls_oews", indicator_id = "oews.employment", classification_system = "SOC", classification_version = oews_cls_version,
                   classification_code = soc, industry_code = industry, period = "2025", value, value_raw, footnotes, source_series_id = series_id,
                   status = fifelse(is.na(value), "not_published", "reported"), vintage = cs_vintage())], xfile)
      fetch_ok <- TRUE
    }
  }
}
if (file.exists(xfile)) {
  g <- fread(xfile, colClasses = list(character = c("industry_code", "classification_code")))
  xind <- g[industry_code == "000000", .(soc = classification_code, employment = value)]
  focal_all <- rbind(oews[industry %in% focal, .(industry, soc, value)], g[industry_code %in% focal, .(industry = industry_code, soc = classification_code, value)])
  focal_all <- unique(focal_all, by = c("industry", "soc"))
  focal_emp <- focal_all[soc %in% need, .(employment = if (all(is.na(value))) NA_real_ else sum(value, na.rm = TRUE)), by = soc]
  tr <- as.data.table(cs_diag_occupations_transferability(as.data.frame(top_soc), as.data.frame(xind), as.data.frame(focal_emp)))
} else {
  tr <- data.table(capability_id = character(), soc = character(), employment_xind = numeric(), employment_focal = numeric(), focal_share = numeric())
}
# Benchmark: the focal industries' share of all US wage-and-salary employment (OEWS 00-0000). An occupation whose
# focal share exceeds this is more concentrated in the focal industries than employment as a whole.
focal_share_all <- sum(tot[industry %in% focal]$total) / tot[industry == "000000"]$total
wcsv(val[order(capability_id)], dir_c, "capability_occupation_validation.csv")
wcsv(unresolved, dir_c, "capability_element_names_unresolved.csv")
soc_titles <- unique(occ_titles[, .(soc = substr(onetsoc_code, 1, 7), title)], by = "soc")
tr[, occupation_label := soc_titles$title[match(soc, soc_titles$soc)]]
tr[, note := sprintf(spec$c8$note, focal_share_all)]
p8d <- merge(tr[!is.na(focal_share)], val[, .(capability_id, capability_name)], by = "capability_id")
setnames(tr, tagn(names(tr)))
wcsv(tr[order(capability_id, soc)], dir_c, paste0(spec$c8$file, ".csv"))

if (nrow(p8d)) {
  med <- p8d[, .(m = median(focal_share)), by = .(capability_id, capability_name)]
  lev <- med[order(m)][, paste0(capability_id, " ", substr(capability_name, 1, 45))]
  p8d[, lab := factor(paste0(capability_id, " ", substr(capability_name, 1, 45)), levels = lev)]
  p8 <- ggplot(p8d, aes(focal_share, lab)) + geom_vline(xintercept = focal_share_all, linetype = "dashed") +
    geom_point(colour = "#1f4e79", alpha = 0.5, size = 1) + scale_x_log10(labels = scales::percent) +
    labs(title = spec$c8$title,
         subtitle = sprintf(spec$c8$subtitle, 100 * focal_share_all),
         x = spec$c8$x_label, y = NULL,
         caption = paste0(note_oews, " ", note_onet, "\n", spec$c8$caption)) +
    theme_cs + theme(axis.text.y = element_text(size = spec$c8$text_size %||% 5.5))
  save_png(p8, paste0(spec$c8$chart_file, ".png"))
}

# Console summary for the report
message("SUMMARY")
print(c3a[industry_code %in% c(focal_indp, "MFG", "3580", "3390") , .(industry_code, metric, value = round(value, 4))])
print(c1[industry_code %in% c(unlist(spec$c1$focal_industries), "000000") & classification_code %in% c("17-0000", "51-0000", "49-0000"), .(industry_code, classification_code, share = round(share, 3), lq = round(lq_vs_cross_industry, 2))])
print(p4d[1:10, .(classification_code, occupation_label, emp_focal, lq = round(lq, 2))])
print(c5[industry_code %in% c(focal_indp, "MFG", "3580", det_inds[1:3]), .(industry_system, industry_code, element_name, v = round(value, 2), cov = round(coverage_employment_share, 2))])
print(e1[sector_a == cf]); print(e2[sector_a == cf][1:8]); print(e3[sector_a == cf][1:8]); print(agree)
print(val[, .(mean_share_in_top = mean(share_curated_in_top, na.rm = TRUE), median_pct = median(median_curated_pct_rank, na.rm = TRUE),
              caps_zero_overlap = sum(n_overlap == 0), n = .N)])
print(summary(tr[[tagn("focal_share")]])); print(val[, .(capability_id, n_curated, n_overlap, median_curated_pct_rank, curated_low)][order(n_overlap)][1:12]); print(unresolved)
message("fetch_ok=", fetch_ok)
