# US Industrial Policy Handbook 2027 research pack, producer "evidence": chapters 2, 6 and 9 and exhibits T09-T12, T14.
#
# Reads the NEIS Industrial Policy Evidence Base (data/evidence_base/studies/*.yml, curated tables, config vocab) with the
# Evidence Base engine (R/evidence_base, scripts/utils/evidence_base_io.R), classifies findings into the brief's chapter
# themes (R/handbook/hb_evidence.R), and writes under outputs/handbook_research_pack/:
#   chapters/02_sector_evidence.md, 06_policy_effectiveness.md, 09_institutional_evidence.md
#   tables/ch02_findings.csv, ch06_findings_by_theme.csv, ch09_findings.csv (+ the supporting ch06_/ch09_ tables)
#   figures/tools/FIG-T09a/b, T10, T11, T12, T14 (+ figure_data, _meta)
#   registries/fragments/evidence_{facts,evidence,sources}.csv
#
# Usage (from the repo root):  Rscript scripts/78_handbook_evidence_exhibits.R
# No composite scores, postures, IPS scores or recommendations are used. NEIS claim verdicts, DESIGN_GUIDANCE and the
# POLICY_IMPLICATIONS_REPORT are deliberately not read.

for (p in c("yaml", "jsonlite", "ggplot2")) if (!requireNamespace(p, quietly = TRUE)) stop("Package '", p, "' is required.")
local({
  fa <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  here <- if (length(fa)) dirname(normalizePath(sub("^--file=", "", fa[1]), winslash = "/")) else "scripts"
  source(file.path(here, "utils", "handbook_io.R"), local = FALSE)
  source(file.path(here, "utils", "evidence_base_io.R"), local = FALSE)
})
root <- hb_find_root(); P <- hb_paths(root); hb_source_engine(root); eb_source_engine(root)
source(file.path(root, "R", "handbook", "hb_evidence.R"), local = FALSE)
R <- hb_renderer(P)
OWNER <- "evidence"; SCRIPT <- "scripts/78_handbook_evidence_exhibits.R"; SNAP <- "2026-12-14"
library(ggplot2)

# ---- load the Evidence Base ----------------------------------------------------------------------------------------
v <- eb_read_vocab(root); st <- eb_read_studies(root); tb <- eb_compile(st$records, st$files)
cur <- lapply(eb_read_curated(root), eb_flatten_records)
led <- eb_read_ledgers(root)
if (nrow(led)) { ap <- eb_apply_reviews(tb, cur, led); tb <- ap$tables; cur <- ap$curated }
eb_date <- tryCatch(system2("git", c("-C", shQuote(root), "log", "-1", "--format=%cs", "--", "data/evidence_base"), stdout = TRUE)[1],
                    error = function(e) NA_character_)
if (is.na(eb_date) || !nzchar(eb_date)) eb_date <- "2026-12-12"
cat(sprintf("Evidence Base: %d studies, %d findings, %d estimates (records dated %s; %d review-ledger rows)\n",
            nrow(tb$studies), nrow(tb$findings), nrow(tb$effect_estimates), eb_date, nrow(led)))

S <- tb$studies; Fd <- tb$findings; E <- tb$effect_estimates; PC <- tb$policy_cases
inst_lab <- stats::setNames(v$instruments$label, v$instruments$eb_instrument_id)
fam_lab <- stats::setNames(v$families$label, v$families$family_id)
tech_lab <- stats::setNames(v$technologies$label, v$technologies$tech_id)
out_lab <- stats::setNames(v$outcomes$label, v$outcomes$outcome_id)

# ---- one row per finding with study, policy-case and classification fields -----------------------------------------
si <- match(Fd$study_id, S$study_id); pi <- match(Fd$policy_case_id, PC$policy_case_id)
pci <- tb$policy_case_instruments
ins_by_pc <- tapply(pci$eb_instrument_id, pci$policy_case_id, function(z) paste(unique(z), collapse = "|"))
x <- data.frame(
  finding_id = Fd$finding_id, study_id = Fd$study_id, policy_case_id = Fd$policy_case_id, pillar = Fd$pillar,
  research_question = hb_ev_clean(Fd$research_question), principal_result = hb_ev_clean(Fd$principal_result),
  mechanism = hb_ev_clean(Fd$mechanism), conditions = hb_ev_clean(Fd$conditions), limitations = hb_ev_clean(Fd$limitations),
  outcome_id = Fd$outcome_id, outcome_category = v$outcomes$category[match(Fd$outcome_id, v$outcomes$outcome_id)],
  effect_sign = Fd$effect_sign, assessment = Fd$assessment, causal_designation = Fd$causal_designation,
  design_features_tested = Fd$design_features_tested, instrument_attribution = Fd$instrument_attribution,
  source_location = hb_ev_clean(Fd$source_location), relevance = Fd$relevance, eb_verification_status = Fd$verification_status,
  verified_by = Fd$verified_by, stringsAsFactors = FALSE)
x$instruments <- unname(ins_by_pc[x$policy_case_id]); x$instruments[is.na(x$policy_case_id)] <- NA
x$primary_instrument <- PC$primary_instrument[pi]
x$families <- vapply(strsplit(ifelse(is.na(x$instruments), "", x$instruments), "|", fixed = TRUE),
                     function(z) paste(unique(v$instruments$family_id[match(z, v$instruments$eb_instrument_id)]), collapse = "|"), "")
x$rationales <- PC$rationales[pi]
x$program <- hb_ev_clean(PC$program[pi]); x$legislation <- PC$legislation[pi]
x$country <- ifelse(is.na(PC$country[pi]), gsub("\\|", "; ", S$countries[si]), PC$country[pi])
x$technologies <- hb_ev_label_ids(ifelse(is.na(PC$technologies[pi]), S$technologies[si], PC$technologies[pi]), tech_lab)
x$period <- hb_ev_clean(ifelse(is.na(PC$implementation_period[pi]), S$study_period[si], PC$implementation_period[pi]))
x$study_period <- hb_ev_clean(S$study_period[si])
x$primary_design <- S$primary_design[si]; x$publication_status <- S$publication_status[si]
x$full_text_availability <- S$full_text_availability[si]
x$evidence_type <- hb_ev_type(x$causal_designation, x$primary_design, x$publication_status)
x$method <- paste0(hb_ev_method_label(x$causal_designation), "; study design: ",
                   gsub("_", " ", x$primary_design))
x$abstract_only <- x$eb_verification_status == "abstract_reviewed"
x$verification_status <- hb_ev_status(x$eb_verification_status)
x$n_estimates <- as.integer(table(factor(E$finding_id, levels = x$finding_id)))
x$in_interaction <- x$finding_id %in% unlist(strsplit(paste(cur$policy_interactions$source_finding_ids, collapse = "|"), "|", fixed = TRUE))
x$in_sequencing <- x$finding_id %in% unlist(strsplit(paste(cur$sequencing_cases$source_finding_ids, collapse = "|"), "|", fixed = TRUE))
x$complementarity_theme <- grepl("complementarity", S$themes[si])
x$citation <- hb_ev_citation(S[si, ]); x$short <- hb_ev_short(S[si, ])
x$intervention <- ifelse(is.na(x$program) | !nzchar(x$program), "No specific programme (mechanism or market study)",
                         paste0(x$program, ifelse(is.na(x$instruments), "", paste0(" [instruments: ", hb_ev_label_ids(x$instruments, inst_lab), "]"))))
x$attribution_note <- ifelse(is.na(x$instruments), "no policy case",
                      ifelse(x$instrument_attribution %in% "package", "package: effect not credited to a single instrument",
                      ifelse(x$instrument_attribution %in% "primary", paste0("credited to primary instrument: ", inst_lab[x$primary_instrument]),
                      ifelse(x$instrument_attribution %in% "single", "single instrument", "attribution not recorded"))))
x$estimate_text <- vapply(x$finding_id, function(f) hb_ev_estimate_text(E[E$finding_id == f, , drop = FALSE]), "")
x$outcome_label <- unname(out_lab[x$outcome_id])

# chapter themes: pillar decides the chapter (sectors -> 2, tools -> 6, institutions -> 9)
x$theme_ch2 <- ifelse(x$pillar == "sectors", hb_ev_classify_ch2(x), NA)
x$theme_ch6 <- ifelse(x$pillar == "tools", hb_ev_classify_ch6(x), NA)
x$theme_ch9 <- ifelse(x$pillar == "institutions", hb_ev_classify_ch9(x), NA)
x$ch9_role <- ifelse(is.na(x$theme_ch9), NA, hb_ev_ch9_role(x))
x$contrary <- ""
for (tc in c("theme_ch2", "theme_ch6", "theme_ch9")) { k <- !is.na(x[[tc]]); x$contrary[k] <- hb_ev_contrary(x[k, ], tc, x$short[k]) }
cat("Theme counts:\n"); for (tc in c("theme_ch2", "theme_ch6", "theme_ch9")) print(table(x[[tc]], useNA = "no"))

# ---- EVID selection and ids ----------------------------------------------------------------------------------------
CH <- list(
  `2` = list(col = "theme_ch2", themes = HB_EV_CH2_THEMES, cap = 12, base = 5000, file = "02_sector_evidence.md",
             title = "Chapter 2. The economics of sectoral industrial policy", table = "ch02_findings.csv"),
  `6` = list(col = "theme_ch6", themes = HB_EV_CH6_THEMES, cap = 12, base = 5200, file = "06_policy_effectiveness.md",
             title = "Chapter 6. Evidence on industrial policy effectiveness", table = "ch06_findings_by_theme.csv"),
  `9` = list(col = "theme_ch9", themes = HB_EV_CH9_THEMES, cap = 8, base = 5600, file = "09_institutional_evidence.md",
             title = "Chapter 9. Evidence on institutional design and delivery", table = "ch09_findings.csv"))
x$evid_id <- NA_character_; x$chapter <- NA_character_; x$theme_label <- NA_character_
for (ch in names(CH)) {
  cfg <- CH[[ch]]; k <- !is.na(x[[cfg$col]])
  x$chapter[k] <- ch; x$theme_label[k] <- unname(cfg$themes[x[[cfg$col]][k]])
  sel <- which(k)[hb_ev_select(x[k, ], cfg$col, cfg$cap)]
  sel <- sel[order(match(x[[cfg$col]][sel], names(cfg$themes)), -hb_ev_priority(x[sel, ]), x$finding_id[sel])]
  x$evid_id[sel] <- sprintf("EVID-%04d", cfg$base + seq_along(sel) - 1)
}
cat(sprintf("EVID rows: %d (ch2 %d, ch6 %d, ch9 %d)\n", sum(!is.na(x$evid_id)), sum(!is.na(x$evid_id) & x$chapter == "2"),
            sum(!is.na(x$evid_id) & x$chapter == "6"), sum(!is.na(x$evid_id) & x$chapter == "9")))

# ---- sources: every study + the NEIS datasets and review documents ------------------------------------------------
S <- S[order(S$study_id), ]
S$src_id <- sprintf("SRC-%04d", 5000 + seq_len(nrow(S)) - 1)
src_studies <- hb_rows(HB_SRC_COLS,
  src_id = S$src_id, type = S$publication_status, author = gsub("\\|", "; ", S$authors), year = S$year,
  title = hb_ev_clean(S$title), publisher = hb_ev_clean(S$journal_or_publisher), url = hb_ev_link(S$doi, S$url),
  accessed = S$extraction_date, locator_note = "Page/table locators are recorded per finding in the evidence registry (EVID rows).",
  license = "", bibtex_key = S$study_id,
  neis_dataset = paste0("NEIS Industrial Policy Evidence Base, data/evidence_base/studies/", S$study_id, ".yml"),
  notes = paste0("eb_study_id=", S$study_id, "; doi=", ifelse(is.na(S$doi), "", S$doi),
                 ifelse(is.na(S$working_paper_id), "", paste0("; working paper=", S$working_paper_id)),
                 "; landing url=", S$url, "; eb review_status=", S$review_status, "; full_text_availability=", S$full_text_availability))
src_neis <- hb_rows(HB_SRC_COLS,
  src_id = c("SRC-6900", "SRC-6901", "SRC-6902", "SRC-6903", "SRC-6904", "SRC-6905", "SRC-6906"),
  type = c("neis_dataset", rep("neis_document", 6)), author = "NEIS Center", year = "2026",
  title = c("NEIS Industrial Policy Evidence Base (study records, findings, effect estimates, curated cross-study tables)",
            "Research gaps and priorities (Evidence Base)", "Policy complementarities and conflicts (Evidence Base)",
            "Policy sequencing review (Evidence Base)", "Institutional evidence review (Evidence Base)",
            "Instrument effectiveness review (Evidence Base)", "Evidence quality framework (Evidence Base)"),
  publisher = "NEIS Center (internal repository)", url = "",
  accessed = SNAP,
  locator_note = c("data/evidence_base/studies/*.yml; curated/*.yml; config/evidence_base/; compiled by R/evidence_base",
                   "docs/evidence_base/RESEARCH_GAPS_AND_PRIORITIES.md", "docs/evidence_base/POLICY_COMPLEMENTARITIES_AND_CONFLICTS.md",
                   "docs/evidence_base/POLICY_SEQUENCING_REVIEW.md", "docs/evidence_base/INSTITUTIONAL_EVIDENCE_REVIEW.md",
                   "docs/evidence_base/INSTRUMENT_EFFECTIVENESS_REVIEW.md", "docs/evidence_base/EVIDENCE_QUALITY_FRAMEWORK.md"),
  license = "internal", bibtex_key = c("neis2026evidencebase", "neis2026researchgaps", "neis2026complementarities",
                                       "neis2026sequencing", "neis2026institutional", "neis2026instrument", "neis2026quality"),
  neis_dataset = "NEIS Industrial Policy Evidence Base", notes = paste0("origin/main a8074fc2; Evidence Base records dated ", eb_date))
src <- rbind(src_studies, src_neis)
study_src <- stats::setNames(S$src_id, S$study_id)
x$source_id <- unname(study_src[x$study_id])
SRC_EB <- "SRC-6900"

# ---- evidence registry fragment ------------------------------------------------------------------------------------
ev <- x[!is.na(x$evid_id), ]; ev <- ev[order(ev$evid_id), ]
evid <- hb_rows(HB_EVID_COLS,
  evid_id = ev$evid_id, chapter = ev$chapter, theme = ev$theme_label, eb_study_id = ev$study_id, eb_finding_id = ev$finding_id,
  citation = ev$citation, research_question = ev$research_question, intervention = ev$intervention, country = ev$country,
  sector = ev$technologies, period = ev$period, method = ev$method, evidence_type = ev$evidence_type,
  finding = paste0(ifelse(ev$abstract_only, "[Abstract only] ", ""), ev$principal_result),
  effect_estimate = ev$estimate_text, outcome = paste0(ev$outcome_label, " (", ev$outcome_id, ")"),
  limitations = paste0(ev$limitations, ifelse(nzchar(ev$conditions), paste0(" Conditions: ", ev$conditions), ""),
                       " Instrument attribution: ", ev$attribution_note, ".",
                       ifelse(ev$abstract_only, " Extracted from the abstract only; no full-text check.", "")),
  contradictory = ev$contrary, location = ev$source_location, source_id = ev$source_id,
  verification_status = ev$verification_status)
hb_write_fragment(evid, "evidence", OWNER, P)

# ---- chapter tables (full detail) ----------------------------------------------------------------------------------
tab_cols <- c("evid_id", "theme_label", "finding_id", "study_id", "source_id", "short", "citation", "research_question",
              "intervention", "attribution_note", "country", "technologies", "period", "evidence_type", "method", "outcome_id",
              "outcome_label", "assessment", "principal_result", "mechanism", "conditions", "limitations", "estimate_text",
              "contrary", "source_location", "eb_verification_status", "verification_status", "abstract_only")
for (ch in names(CH)) {
  cfg <- CH[[ch]]; d <- x[x$chapter %in% ch, ]
  d <- d[order(match(d[[cfg$col]], names(cfg$themes)), is.na(d$evid_id), d$evid_id, -hb_ev_priority(d)), ]
  cols <- c(tab_cols, if (ch == "9") "ch9_role")
  out <- d[, cols]; names(out)[names(out) == "theme_label"] <- "theme"; names(out)[names(out) == "short"] <- "study"
  names(out)[names(out) == "assessment"] <- "direction_as_coded"; names(out)[names(out) == "contrary"] <- "qualifying_or_contrary"
  # Editorial boundary (QC 2026-12-14): authors' normative conclusions recorded in `conditions` are labelled as such.
  nrm <- grepl("^Recommends ", out$conditions)
  out$conditions[nrm] <- paste0("Authors' normative conclusion (not an estimated effect): ", sub("^Recommends ", "", out$conditions[nrm]))
  hb_write_csv(out, file.path(P$tables, cfg$table))
}

# ---- T09: coverage by instrument family x outcome category ---------------------------------------------------------
links <- eb_finding_links(tb, v)
fams <- v$families$family_id[order(v$families$order)]
cats <- names(HB_EV_OUTCOME_CAT_LABEL)
cov <- hb_ev_coverage(links, fams, cats)
cov$family <- fam_lab[cov$family_id]; cov$outcome <- HB_EV_OUTCOME_CAT_LABEL[cov$outcome_category]
hb_write_csv(cov, file.path(P$tables, "ch06_evidence_coverage.csv"))
inst_cov <- do.call(rbind, lapply(split(links[links$eb_instrument_id %in% v$instruments$eb_instrument_id, ], links$eb_instrument_id[links$eb_instrument_id %in% v$instruments$eb_instrument_id]), function(d) {
  a <- d[d$attribution %in% c("single", "primary"), ]; p <- d[!d$attribution %in% c("single", "primary"), ]
  data.frame(eb_instrument_id = d$eb_instrument_id[1], instrument = unname(inst_lab[d$eb_instrument_id[1]]), family_id = d$family_id[1],
             attributed_studies = length(unique(a$study_id)), attributed_findings = length(unique(a$finding_id)),
             attributed_causal_studies = length(unique(a$study_id[a$evidence_class %in% c("causal", "structural")])),
             package_findings = length(unique(p$finding_id)),
             outcome_categories_attributed = paste(sort(unique(a$outcome_category)), collapse = "|"), stringsAsFactors = FALSE)
}))
miss_inst <- setdiff(v$instruments$eb_instrument_id, inst_cov$eb_instrument_id)
if (length(miss_inst)) inst_cov <- rbind(inst_cov, data.frame(eb_instrument_id = miss_inst, instrument = unname(inst_lab[miss_inst]),
  family_id = v$instruments$family_id[match(miss_inst, v$instruments$eb_instrument_id)], attributed_studies = 0L,
  attributed_findings = 0L, attributed_causal_studies = 0L, package_findings = 0L, outcome_categories_attributed = "",
  stringsAsFactors = FALSE))
inst_cov <- inst_cov[order(match(inst_cov$family_id, fams), inst_cov$eb_instrument_id), ]
hb_write_csv(inst_cov, file.path(P$tables, "ch06_evidence_coverage_by_instrument.csv"))
n_elig <- length(unique(links$finding_id)); n_elig_studies <- length(unique(links$study_id))

src_note_eb <- sprintf(paste0("Primary sources: the individual studies (full references in the research-pack bibliography, ",
  "SRC-5000 to SRC-%04d). NEIS dataset: Industrial Policy Evidence Base, data/evidence_base/studies/*.yml and curated/*.yml ",
  "(origin/main a8074fc2, records dated %s), compiled with R/evidence_base (eb_compile, eb_finding_links) by %s."),
  5000 + nrow(S) - 1, eb_date, SCRIPT)
heat <- function(d, val, lab, title_fill) {
  d$family <- factor(hb_wrap(d$family, 24), levels = rev(hb_wrap(fam_lab[fams], 24)))
  d$outcome <- factor(hb_wrap(d$outcome, 12), levels = hb_wrap(HB_EV_OUTCOME_CAT_LABEL, 12))
  ggplot(d, aes(outcome, family)) +
    geom_tile(aes(fill = .data[[val]]), colour = "white", linewidth = 0.6) +
    geom_text(aes(label = .data[[lab]], colour = .data[[val]] > max(.data[[val]]) * 0.55), size = hb_pt(7.2), family = R$family) +
    scale_fill_gradientn(colours = c("#ffffff", HB_SEQ), name = title_fill) +
    scale_colour_manual(values = c(`TRUE` = "white", `FALSE` = HB_INK[["primary"]]), guide = "none") +
    scale_x_discrete(position = "top") + labs(x = NULL, y = NULL) +
    hb_theme(family = R$family) + theme(legend.position = "bottom", legend.title = element_text(size = 7.5),
                                        legend.key.width = unit(2.2, "lines"), axis.text.x = element_text(size = 7.2))
}
cov$lab_att <- paste0(cov$attributed_studies, " / ", cov$attributed_findings)
cov$lab_pkg <- paste0(cov$package_studies, " / ", cov$package_findings)
fact_ids_t09 <- c("FACT-5010", "FACT-5011")
s09a <- hb_figure("FIG-T09a", heat(cov, "attributed_studies", "lab_att", "Studies credited to one instrument"), cov,
  title = "Where the Evidence Base has instrument-level findings",
  subtitle = "Studies / findings credited to a single instrument, by instrument family and outcome category. Coverage only, not effect direction.",
  question = "How many studies and findings in the Evidence Base evaluate each instrument family against each outcome category, counting only findings credited to a single instrument?",
  units = "Number of studies / number of findings", period = "Studies published 1980s-2026 (Evidence Base records dated 2026-12-12)",
  denominator = sprintf("%d findings from %d studies at draft-extraction status or above (abstract-only findings excluded, as in the Evidence Base gap map)", n_elig, n_elig_studies),
  source_note = src_note_eb,
  caveats = c("A cell counts findings whose instrument attribution is 'single' or 'primary' (or whose policy case has one instrument); package findings are in FIG-T09b.",
              "A study can appear in several cells. Counts measure research coverage, not effectiveness, and say nothing about the direction of effects.",
              "Zero means no finding was extracted for the cell; it is a real zero for this corpus, not missing data. The corpus is a targeted review, not a census of the literature."),
  verification_status = "repository_computed",
  explanation = "Each cell shows how many studies (and findings) in the Evidence Base evaluate an instrument family against an outcome category when the effect can be credited to one instrument.",
  interpretation_risks = c("Do not read darker cells as more effective instruments.", "Coverage reflects the Evidence Base search protocol and extraction waves (241 studies), not the whole literature.",
                           "Underlying findings are AI-extracted (285 of 993 AI source-checked; none researcher-verified)."),
  chapter = "6", body_h = 4.2, fact_ids = fact_ids_t09, src_ids = SRC_EB, script = SCRIPT)
R$save(s09a, "tools")
s09b <- hb_figure("FIG-T09b", heat(cov, "package_findings", "lab_pkg", "Package-attributed findings"), cov,
  title = "Findings that evaluate policy packages rather than single instruments",
  subtitle = "Studies / findings whose effect the Evidence Base attributes to a package of instruments, by family of each instrument in the package.",
  question = "How many studies and findings evaluate instruments only as part of a package, so that the effect cannot be credited to one instrument?",
  units = "Number of studies / number of findings", period = "Studies published 1980s-2026 (Evidence Base records dated 2026-12-12)",
  denominator = sprintf("%d findings from %d studies at draft-extraction status or above", n_elig, n_elig_studies),
  source_note = src_note_eb,
  caveats = c("A package finding is counted once in every family that has an instrument in the package, so rows are not additive.",
              "Package findings include findings with attribution 'package' and the non-primary instruments of findings credited to a primary instrument.",
              "Findings with no recorded attribution and several instruments are treated as package findings (Evidence Base rule)."),
  verification_status = "repository_computed",
  explanation = "Each cell shows how much of the evidence on an instrument family comes from evaluations of bundles (for example Korea's Heavy and Chemical Industry drive), where no single instrument can be credited.",
  interpretation_risks = c("Package evidence cannot be used to rank single instruments.", "Counts are coverage, not effect direction."),
  chapter = "6", body_h = 4.2, fact_ids = "FACT-5006", src_ids = SRC_EB, script = SCRIPT)
R$save(s09b, "tools")

# ---- T10 / T11: selected estimates (dot-range, panels share units, no pooled line) --------------------------------
est_panel <- function(spec) do.call(rbind, lapply(names(spec), function(p) data.frame(panel = p, estimate_id = spec[[p]], stringsAsFactors = FALSE)))
T10_SPEC <- list(
  "Inframarginal share of tax-credit-supported US wind and solar additions (percent of additions)" =
    c("bistline2025inframarginal-e1", "bistline2025inframarginal-e2", "barradale2010impact-e2"),
  "Investment semi-elasticity to the present value of depreciation deductions (US bonus depreciation)" =
    c("zwick2017tax-e1", "zwick2017tax-e2", "zwick2017tax-e3"),
  "Change in probability of later venture capital after an R&D grant award (0-1 scale)" =
    c("howell2017financing-e1", "howell2025opening-e2"),
  "Company-financed R&D after public R&D support (log points)" = c("lach2002subsidies-e4", "falck2010industrial-e3"),
  "R&D intensity of SEMATECH members relative to non-members (percentage points of sales)" = c("irwin1996high-e1", "irwin1996high-e2"))
T11_SPEC <- list(
  "Productivity effect, log points (TFP or value added per worker)" =
    c("greenstone2010identifying-e1", "lane2025manufacturing-e4", "lagedesousa2018relaxing-e1", "lagedesousa2018relaxing-e2",
      "lu2019place-e4", "martin2011public-e1"),
  "Learning rate: percent cost or price reduction per doubling of cumulative output (negative = cost increase)" =
    c("goldberg2024industrial-e1", "qiu2012price-e1", "qiu2012price-e3", "egli2018dynamic-e2", "eashgates2020sources-e1"),
  "Export or comparative-advantage effect, log points" =
    c("lane2025manufacturing-e2", "gnutzmannmkrtchyan2018peeling-e2", "gnutzmannmkrtchyan2018peeling-e3"))
est_data <- function(spec) {
  d <- est_panel(spec); e <- E[match(d$estimate_id, E$estimate_id), ]
  if (anyNA(e$estimate_id)) stop("Unknown estimate ids: ", paste(d$estimate_id[is.na(e$estimate_id)], collapse = ", "))
  f <- x[match(e$finding_id, x$finding_id), ]
  se <- suppressWarnings(as.numeric(e$standard_error)); lo <- suppressWarnings(as.numeric(e$ci_lower)); hi <- suppressWarnings(as.numeric(e$ci_upper))
  lo <- ifelse(is.na(lo) & !is.na(se), e$estimate - 1.96 * se, lo); hi <- ifelse(is.na(hi) & !is.na(se), e$estimate + 1.96 * se, hi)
  data.frame(panel = d$panel, estimate_id = e$estimate_id, finding_id = e$finding_id, study = f$short, country = f$country,
             program = f$program, estimate = e$estimate, low = lo,
             high = hi, interval = ifelse(!is.na(e$ci_lower), "reported CI", ifelse(!is.na(se), "estimate +/- 1.96 SE", "none reported")),
             unit = hb_ev_clean(e$unit), outcome_measure = hb_ev_clean(e$outcome_measure), treatment_measure = hb_ev_clean(e$treatment_measure),
             estimate_type = e$estimate_type, significance = e$significance, evidence_type = f$evidence_type, method = hb_ev_method_label(f$causal_designation),
             attribution = f$attribution_note, source_location = hb_ev_clean(e$source_location),
             eb_verification_status = e$verification_status, verification_status = hb_ev_status(e$verification_status),
             evid_id = f$evid_id, source_id = f$source_id, stringsAsFactors = FALSE)
}
dot_plot <- function(d, wrap_panel = 70) {
  d$row <- paste0(d$study, ", ", d$country, ifelse(d$verification_status == "ai_extracted", " (draft)", ""), ": ",
                  hb_ev_trunc(d$outcome_measure, 48))
  d$row <- make.unique(d$row, sep = " #"); d$row <- factor(d$row, levels = rev(unique(d$row)))
  d$panel <- factor(hb_wrap(d$panel, wrap_panel), levels = unique(hb_wrap(d$panel, wrap_panel)))
  type_col <- c(causal = HB_NEIS[["dark_blue"]], structural_model = HB_NEIS[["purple"]], descriptive = HB_NEIS[["orange"]],
                audit_finding = HB_NEIS[["teal"]], historical_case = HB_NEIS[["gold"]], other = HB_NEIS[["grey"]], review = HB_NEIS[["grey"]])
  ggplot(d, aes(estimate, row)) +
    geom_vline(xintercept = 0, colour = HB_INK[["hairline"]], linewidth = 0.4) +
    geom_errorbarh(aes(xmin = low, xmax = high), height = 0.25, colour = HB_INK[["muted"]], linewidth = 0.4, na.rm = TRUE) +
    geom_point(aes(colour = evidence_type), size = 2.1) +
    geom_text(aes(label = vapply(estimate, function(z) format(signif(z, 3), drop0trailing = TRUE, trim = TRUE, scientific = FALSE), "")), vjust = -0.9, size = hb_pt(6.6), colour = HB_INK[["secondary"]], family = R$family) +
    facet_wrap(~panel, ncol = 1, scales = "free") +
    scale_colour_manual(values = type_col, labels = function(z) gsub("_", " ", z)) +
    scale_y_discrete(labels = function(z) hb_wrap(z, 44), expand = expansion(add = 0.8)) +
    labs(x = "Estimate in the panel's units (as reported by the authors)", y = NULL) +
    hb_theme(family = R$family, grid = "x") + theme(strip.text = element_text(size = 7.6), axis.text.y = element_text(size = 6.8))
}
d10 <- est_data(T10_SPEC); d11 <- est_data(T11_SPEC)
inv_all <- E[E$finding_id %in% x$finding_id[x$outcome_category %in% "investment" | x$outcome_id %in% c("private_finance_mobilized")], ]
prd_all <- E[E$finding_id %in% x$finding_id[x$outcome_id %in% c("productivity", "competitiveness", "exports", "domestic_value_added", "learning", "firm_entry_exit")], ]
est_table <- function(e) { f <- x[match(e$finding_id, x$finding_id), ]
  data.frame(estimate_id = e$estimate_id, finding_id = e$finding_id, evid_id = f$evid_id, study = f$short, source_id = f$source_id,
             country = f$country, program = f$program, instruments = hb_ev_label_ids(f$instruments, inst_lab), attribution = f$attribution_note,
             outcome_id = f$outcome_id, outcome_measure = hb_ev_clean(e$outcome_measure), treatment_measure = hb_ev_clean(e$treatment_measure),
             estimate = e$estimate, unit = hb_ev_clean(e$unit), standard_error = e$standard_error, ci_lower = e$ci_lower, ci_upper = e$ci_upper,
             significance = e$significance, estimate_type = e$estimate_type, evidence_type = f$evidence_type, method = f$method,
             time_horizon = hb_ev_clean(e$time_horizon), source_location = hb_ev_clean(e$source_location),
             eb_verification_status = e$verification_status, stringsAsFactors = FALSE) }
hb_write_csv(est_table(inv_all), file.path(P$tables, "ch06_additionality_estimates.csv"))
hb_write_csv(est_table(prd_all), file.path(P$tables, "ch06_productivity_estimates.csv"))
s10 <- hb_figure("FIG-T10", dot_plot(d10), d10,
  title = "Selected estimates of investment additionality",
  subtitle = "Each dot is one reported estimate; bars are reported confidence intervals or +/- 1.96 standard errors. Panels have different units; no pooled estimate.",
  question = "What do selected studies in the Evidence Base estimate about whether public support changed private investment, by instrument and method?",
  units = "Authors' units, stated in each panel title", period = "Programmes 1980s-2023 (see figure data for each study period)",
  denominator = sprintf("%d estimates selected from %d effect estimates on investment outcomes (all listed in tables/ch06_additionality_estimates.csv)", nrow(d10), nrow(inv_all)),
  source_note = paste0("Primary sources: Bistline et al. (2025) Table 2-3; Barradale (2010) Table 2; Zwick and Mahon (2017) Tables 3, 6, 7; Howell (2017) Table 4; ",
                       "Howell et al. (2025) Table 2; Lach (2002) Table 10; Falck et al. (2010) Table 1; Irwin and Klenow (1996) Table 3 (exact locators in figure data). ", src_note_eb),
  caveats = c("Estimates are shown only beside estimates in the same unit; panels are not comparable with each other.",
              "Selection favours estimates with a common unit inside a panel and a source-checked locator; it is not a sample of the literature and carries no weight.",
              "Bistline et al. use an observational elasticity-based method; Barradale is a developer survey; the others are quasi-experimental.",
              "Bistline et al. estimates are package-attributed (PTC and ITC together).", "Draft rows have not had an AI source check."),
  verification_status = "ai_source_checked",
  explanation = "The figure lists selected additionality estimates by instrument and method, with each panel limited to one unit of measurement so that estimates are only placed next to comparable ones.",
  interpretation_risks = c("Do not average across panels or rows.", "A larger number in one panel is not comparable with a number in another panel.",
                           "Investment responses differ by firm size, tax position and market conditions (for example Zwick and Mahon's nontaxable firms)."),
  chapter = "6", body_h = 8.2, fact_ids = character(), src_ids = unique(c(d10$source_id, SRC_EB)), script = SCRIPT)
R$save(s10, "tools")
s11 <- hb_figure("FIG-T11", dot_plot(d11), d11,
  title = "Selected estimates of productivity, learning and competitiveness outcomes",
  subtitle = "Each dot is one reported estimate; bars are reported confidence intervals or +/- 1.96 standard errors. Panels have different units; no pooled estimate.",
  question = "What do selected studies in the Evidence Base estimate about productivity, learning-by-doing and export competitiveness outcomes of industrial policy?",
  units = "Authors' units, stated in each panel title", period = "Programmes 1811-2023 (see figure data for each study period)",
  denominator = sprintf("%d estimates selected from %d effect estimates on productivity, learning, competitiveness, export, value-added and entry outcomes (tables/ch06_productivity_estimates.csv)", nrow(d11), nrow(prd_all)),
  source_note = paste0("Primary sources: Greenstone, Hornbeck and Moretti (2010) Table 5; Lane (2025) Tables II-III; Lage de Sousa and Ottaviano (2018) Table 7; Lu, Wang and Zhu (2019) Table 3; ",
                       "Martin, Mayer and Mayneris (2011) Table 4; Goldberg et al. (2024) section 6.4; Qiu and Anadon (2012) Table 5; Egli, Steffen and Schmidt (2018) Fig. 4a; ",
                       "Eash-Gates et al. (2020) section 2.1; Gnutzmann-Mkrtchyan and Henn (2018) Table 2 (exact locators in figure data). ", src_note_eb),
  caveats = c("Panels group estimates reported in the same unit; outcome definitions still differ within a panel (TFP versus value added per worker; cost versus bid price versus debt margin).",
              "Learning rates are descriptive or associational except Goldberg et al.; Egli et al. measure the learning rate of the debt margin (financing cost), not production cost.",
              "Lane (2025) and Lu et al. (2019) evaluate packages; Lage de Sousa and Ottaviano estimate effects on surviving repeat borrowers.",
              "Eash-Gates et al. report a negative learning rate (costs rose with cumulative US nuclear capacity)."),
  verification_status = "ai_source_checked",
  explanation = "The figure lists selected estimates of productivity, learning-by-doing and export-competitiveness effects with the method used, grouping only estimates that share a unit.",
  interpretation_risks = c("Do not average across panels or rows.", "Learning rates in different technologies measure different cost concepts.",
                           "Historical and foreign cases (Korea 1970s, Brazil, China SEZs) may not transfer to contemporary US conditions."),
  chapter = "6", body_h = 9, fact_ids = character(), src_ids = unique(c(d11$source_id, SRC_EB)), script = SCRIPT)
R$save(s11, "tools")

# ---- T12: curated policy interactions -----------------------------------------------------------------------------
pin <- cur$policy_interactions
lab_int <- function(z) { l <- unname(inst_lab[z]); ifelse(is.na(l), gsub("_", " ", z), l) }
basis_lv <- c("empirically_established", "plausible_mechanism_with_evidence", "expert_judgement", "theoretical_hypothesis", "unverified_assumption")
type_lv <- c("positive_complementarity", "shared_enabling_investment", "necessary_prerequisite", "dynamic_interaction",
             "overlapping_support", "substitution", "negative_interaction")
d12 <- data.frame(interaction_id = pin$interaction_id, intervention_a = pin$intervention_a, intervention_b = pin$intervention_b,
                  pair = paste0(lab_int(pin$intervention_a), " + ", lab_int(pin$intervention_b)),
                  interaction_type = pin$interaction_type, evidence_basis = pin$evidence_basis,
                  outcome_affected = hb_ev_clean(pin$outcome_affected), description = hb_ev_clean(pin$description),
                  interaction_effect = hb_ev_clean(pin$interaction_effect), necessary_conditions = hb_ev_clean(pin$necessary_conditions),
                  evidence_quality = hb_ev_clean(pin$evidence_quality), source_study_ids = pin$source_study_ids,
                  source_finding_ids = pin$source_finding_ids, stringsAsFactors = FALSE)
d12$source_ids <- vapply(strsplit(ifelse(is.na(d12$source_study_ids), "", d12$source_study_ids), "|", fixed = TRUE),
                         function(z) paste(stats::na.omit(unname(study_src[z])), collapse = ";"), "")
d12$evid_ids <- vapply(strsplit(ifelse(is.na(d12$source_finding_ids), "", d12$source_finding_ids), "|", fixed = TRUE),
                       function(z) paste(stats::na.omit(x$evid_id[match(z, x$finding_id)]), collapse = ";"), "")
hb_write_csv(d12, file.path(P$tables, "ch06_policy_interactions.csv"))
p12d <- d12
p12d$type <- factor(hb_wrap(gsub("_", " ", p12d$interaction_type), 13), levels = hb_wrap(gsub("_", " ", type_lv), 13))
p12d$basis <- factor(gsub("_", " ", p12d$evidence_basis), levels = gsub("_", " ", basis_lv))
p12d$label <- paste0(p12d$interaction_id, "  ", p12d$pair)
p12d <- p12d[order(p12d$type, p12d$basis, p12d$label), ]
p12d$label <- factor(p12d$label, levels = rev(unique(p12d$label)))
p12 <- ggplot(p12d, aes(basis, label)) +
  geom_point(colour = HB_NEIS[["dark_blue"]], size = 2) +
  facet_grid(type ~ ., scales = "free_y", space = "free_y", switch = "y") +
  scale_x_discrete(labels = function(z) hb_wrap(z, 14), position = "top", drop = FALSE) +
  scale_y_discrete(labels = function(z) hb_wrap(z, 66)) + labs(x = "Evidence basis recorded in the Evidence Base", y = NULL) +
  hb_theme(family = R$family, grid = "both") +
  theme(strip.placement = "outside", strip.text.y.left = element_text(angle = 0, size = 6.8, hjust = 1, face = "bold"),
        axis.text.y = element_text(size = 6.4), axis.text.x = element_text(size = 6.8), panel.spacing.y = unit(0.25, "lines"))
s12 <- hb_figure("FIG-T12", p12, d12,
  title = "Documented policy complementarities, substitutions and conflicts",
  subtitle = "Instrument pairs in the Evidence Base interaction register, by interaction type (rows) and the evidence basis recorded for the interaction (columns).",
  question = "Which interactions between industrial policy instruments are documented in the Evidence Base, of what type, and on what evidence basis?",
  units = "Instrument pairs (one dot per curated interaction record)", period = "Studies in the Evidence Base (records dated 2026-12-12)",
  denominator = sprintf("%d curated interaction records (data/evidence_base/curated/policy_interactions.yml)", nrow(d12)),
  source_note = paste0("Primary sources: the studies listed per interaction in figure data (source_study_ids; SRC ids in source_ids). ",
                       "NEIS dataset: Industrial Policy Evidence Base curated interaction register (policy_interactions.yml) and POLICY_COMPLEMENTARITIES_AND_CONFLICTS.md (SRC-6902). ", src_note_eb),
  caveats = c("The evidence basis refers to the interaction itself; in most records the component effects were estimated separately and the interaction was not jointly estimated.",
              "Interaction types and evidence bases are curated classifications by the Evidence Base (AI-drafted, not researcher-verified).",
              "Some records pair an instrument with itself (for example tariff + tariff for retaliation) or use intervention names that are not in the instrument vocabulary."),
  verification_status = "ai_extracted",
  explanation = "The figure lists each documented instrument interaction, grouped by type, and shows how strong the recorded basis for the interaction is, from empirically established to unverified assumption.",
  interpretation_risks = c("The register records documented interactions, not all interactions; absence of a pair is not evidence of no interaction.",
                           "Counts of pairs by type are not a measure of how often instruments complement or conflict."),
  chapter = "6", body_h = 11.5, fact_ids = "FACT-5012", src_ids = unique(c(SRC_EB, "SRC-6902", unlist(strsplit(d12$source_ids, ";")))), script = SCRIPT)
R$save(s12, "tools")

# ---- T14: evidence gaps ------------------------------------------------------------------------------------------
gap_doc <- data.frame(
  gap_id = sprintf("GAP-%02d", 1:12),
  area = c("International coordination instruments", "International coordination instruments", "Critical-minerals instruments",
           "Batteries and EVs", "Grid equipment", "Nuclear and advanced thermal", "Solar and wind manufacturing", "Semiconductors",
           "Green hydrogen", "Coordinated versus unilateral strategies", "Burden-sharing and incentive compatibility", "Verification"),
  gap = c("Joint stockpiles, coordinated public finance and plurilateral industrial agreements have no empirical evaluation in the corpus.",
          "International-coordination findings are mostly package-attributed or non-causal; three instrument-barrier pairs rest on single studies.",
          "Stockpile releases, price floors, offtake-backed finance and recycling support: no causal evidence (one modelled valuation of the DoD-MP Materials package).",
          "No evaluation of manufacturing support (45X, 48C, firm-specific deals, DOE grants).",
          "No instrument evaluation for equipment: procurement, standardisation, GOES tariffs, domestic content.",
          "No causal cost-learning evidence; no evaluation of FOAK or advanced-reactor support (0 causal findings).",
          "No evaluation of manufacturing credits and no documented durable manufacturing success case.",
          "No ex-post evaluation of CHIPS fab grants beyond local labour markets.",
          "No causal evidence (0 causal findings); no hub outcome tracking.",
          "No study compares coordinated strategies with unilateral intervention, self-sufficiency and open markets on the same outcome; the comparison is modelled only.",
          "No empirical evidence on burden-sharing or incentive compatibility in coordination arrangements.",
          "No finding or effect estimate is researcher-verified; 75 findings are abstract-only."),
  doc_locator = c("RESEARCH_GAPS_AND_PRIORITIES.md section 3", "RESEARCH_GAPS_AND_PRIORITIES.md section 3 (update 2026-12-12)",
                  "RESEARCH_GAPS_AND_PRIORITIES.md section 3", rep("RESEARCH_GAPS_AND_PRIORITIES.md section 4 (table)", 6),
                  "RESEARCH_GAPS_AND_PRIORITIES.md section 3 (update 2026-12-12)", "RESEARCH_GAPS_AND_PRIORITIES.md section 3 (update 2026-12-12)",
                  "RESEARCH_GAPS_AND_PRIORITIES.md sections 1 and 8"),
  source_id = "SRC-6901", verification_status = "ai_extracted", stringsAsFactors = FALSE)
hb_write_csv(gap_doc, file.path(P$tables, "ch06_documented_evidence_gaps.csv"))
d14 <- cov; d14$gap_status <- factor(d14$gap_status, levels = HB_EV_GAP_LEVELS)
d14$family_w <- factor(hb_wrap(d14$family, 24), levels = rev(hb_wrap(fam_lab[fams], 24)))
d14$outcome_w <- factor(hb_wrap(d14$outcome, 12), levels = hb_wrap(HB_EV_OUTCOME_CAT_LABEL, 12))
d14$lab <- ifelse(d14$attributed_causal_studies > 0, as.character(d14$attributed_causal_studies), "")
gap_fill <- stats::setNames(c("#ffffff", "#e5e7eb", HB_SEQ[1], HB_SEQ[2], HB_SEQ[4]), HB_EV_GAP_LEVELS)
p14 <- ggplot(d14, aes(outcome_w, family_w)) +
  geom_tile(aes(fill = gap_status), colour = HB_INK[["hairline"]], linewidth = 0.3) +
  geom_text(aes(label = lab, colour = gap_status == HB_EV_GAP_LEVELS[5]), size = hb_pt(7.2), family = R$family) +
  scale_fill_manual(values = gap_fill, drop = FALSE, labels = function(z) hb_wrap(z, 22)) +
  scale_colour_manual(values = c(`TRUE` = "white", `FALSE` = HB_INK[["primary"]]), guide = "none") +
  scale_x_discrete(position = "top") + labs(x = NULL, y = NULL) +
  guides(fill = guide_legend(nrow = 2, override.aes = list(colour = HB_INK[["hairline"]]))) +
  hb_theme(family = R$family) + theme(legend.position = "bottom", legend.text = element_text(size = 7), axis.text.x = element_text(size = 7.2))
s14 <- hb_figure("FIG-T14", p14, d14[, setdiff(names(d14), c("family_w", "outcome_w", "lab"))],
  title = "Empirical evidence gaps by instrument family and outcome",
  subtitle = "Strongest instrument-level evidence recorded in each cell; numbers are studies with causal or structural findings credited to a single instrument.",
  question = "For which instrument family and outcome combinations does the Evidence Base hold no credible instrument-level evaluation?",
  units = "Category of coverage (number of causal or structural studies shown in the cell)", period = "Studies published 1980s-2026 (Evidence Base records dated 2026-12-12)",
  denominator = sprintf("%d findings from %d studies at draft-extraction status or above; 8 instrument families x 8 outcome categories", n_elig, n_elig_studies),
  source_note = paste0("NEIS dataset: Industrial Policy Evidence Base coverage computed as in the Evidence Base gap map (attribution-aware) and RESEARCH_GAPS_AND_PRIORITIES.md sections 2-4 (SRC-6901). ", src_note_eb),
  caveats = c("'Credible evaluation' is defined mechanically as at least one causal (experimental or quasi-experimental) or structural finding credited to a single instrument; it is not a quality judgement on individual studies.",
              "Family-level cells can hide gaps for individual instruments (tables/ch06_evidence_coverage_by_instrument.csv) and for sectors (tables/ch06_documented_evidence_gaps.csv).",
              "'No findings' is an observed zero in this corpus, which is a targeted review rather than a census of the literature."),
  verification_status = "repository_computed",
  explanation = "The figure classifies each instrument family and outcome category by the strongest instrument-level evidence in the Evidence Base, from no findings at all to two or more studies with causal or structural identification.",
  interpretation_risks = c("A covered cell does not mean the instrument works; it means it has been evaluated.", "Gaps reflect the corpus, which may miss relevant studies."),
  chapter = "6", body_h = 4.4, fact_ids = c("FACT-5010", "FACT-5011"), src_ids = c(SRC_EB, "SRC-6901"), script = SCRIPT)
R$save(s14, "tools")

# ---- supporting curated tables ------------------------------------------------------------------------------------
sq <- cur$sequencing_cases
sq$evid_ids <- vapply(strsplit(ifelse(is.na(sq$source_finding_ids), "", sq$source_finding_ids), "|", fixed = TRUE),
                      function(z) paste(stats::na.omit(x$evid_id[match(z, x$finding_id)]), collapse = ";"), "")
hb_write_csv(as.data.frame(lapply(sq, hb_ev_clean)), file.path(P$tables, "ch06_sequencing_cases.csv"))
ic <- cur$institutional_cases
ic$source_ids <- vapply(strsplit(ifelse(is.na(ic$source_study_ids), "", ic$source_study_ids), "|", fixed = TRUE),
                        function(z) paste(stats::na.omit(unname(study_src[z])), collapse = ";"), "")
ic$evid_ids <- vapply(strsplit(ifelse(is.na(ic$source_finding_ids), "", ic$source_finding_ids), "|", fixed = TRUE),
                      function(z) paste(stats::na.omit(x$evid_id[match(z, x$finding_id)]), collapse = ";"), "")
hb_write_csv(as.data.frame(lapply(ic, hb_ev_clean)), file.path(P$tables, "ch09_institutional_cases.csv"))

# ---- facts --------------------------------------------------------------------------------------------------------
vs_tab <- table(Fd$verification_status); cd <- table(Fd$causal_designation); at <- table(Fd$instrument_attribution, useNA = "ifany")
n_abs_st <- length(unique(Fd$study_id[Fd$verification_status == "abstract_reviewed"]))
n_ft_abs <- sum(S$full_text_availability %in% c("abstract_only", "paywalled_not_read"))
n_us <- sum(grepl("USA", S$countries)); pub <- table(S$publication_status)
n_cells <- nrow(cov); n_nofind <- sum(cov$gap_status == "No findings"); n_nocausal <- sum(cov$attributed_causal_studies == 0)
n_two <- sum(cov$gap_status == HB_EV_GAP_LEVELS[5])
ev_type_tab <- table(x$evidence_type)
loc_eb <- "Computed by scripts/78 from data/evidence_base/studies/*.yml (compiled tables studies, findings, effect_estimates)"
fct <- function(id, ch, stmt, val, unit, rec, cav = "", ex = "", headline = "no", loc = loc_eb, src = SRC_EB)
  hb_rows(HB_FACT_COLS, fact_id = id, chapter = ch, statement = stmt, value = val, unit = unit, geography = "World (studies of many countries)",
          period = paste0("Evidence Base records dated ", eb_date), primary_source_id = src, source_location = loc,
          dataset = "NEIS Industrial Policy Evidence Base", record_id = rec, verification_status = "repository_computed",
          caveats = cav, exhibit_ids = ex, headline = headline)
facts <- rbind(
  fct("FACT-5000", "6", sprintf("The NEIS Industrial Policy Evidence Base holds %d study records with %d coded findings and %d effect estimates.", nrow(S), nrow(Fd), nrow(E)),
      nrow(S), "studies", "studies; findings; effect_estimates", "A targeted review built in extraction waves (2026-12-09 to 2026-12-12), not a census of the literature.", headline = "yes"),
  fct("FACT-5001", "6", sprintf("Of the %d findings, %d are AI source-checked, %d are draft AI extractions and %d were extracted from abstracts only; none is researcher-verified.",
      nrow(Fd), vs_tab[["source_checked"]], vs_tab[["draft_extraction"]], vs_tab[["abstract_reviewed"]]),
      vs_tab[["source_checked"]], "findings (AI source-checked)", "findings.verification_status", "AI source-checking is not researcher verification.", headline = "yes"),
  fct("FACT-5002", "6", sprintf("%d of %d effect estimates are AI source-checked and %d are draft extractions; none is researcher-verified or approved for model calibration.",
      sum(E$verification_status == "source_checked"), nrow(E), sum(E$verification_status == "draft_extraction")),
      sum(E$verification_status == "source_checked"), "effect estimates", "effect_estimates.verification_status"),
  fct("FACT-5003", "6", sprintf("%d findings use quasi-experimental designs, %d randomised experiments and %d structural econometric models; %d are descriptive, %d associational, %d calibrated or simulation models, %d qualitative case evidence, %d theory and %d literature syntheses.",
      cd[["causal_quasi_experimental"]], cd[["causal_experimental"]], cd[["causal_structural"]], cd[["descriptive"]], cd[["associational"]], cd[["modelled"]],
      cd[["qualitative_mechanism"]], cd[["theoretical_mechanism"]], cd[["synthesis"]]),
      cd[["causal_quasi_experimental"]] + cd[["causal_experimental"]] + cd[["causal_structural"]], "findings with causal or structural identification",
      "findings.causal_designation", "Design labels are AI-coded per finding.", headline = "yes"),
  fct("FACT-5004", "6", sprintf("Handbook evidence types across all findings: causal %d, structural or simulation model %d, descriptive %d, audit finding %d, historical or case evidence %d, review %d, theory/other %d.",
      ev_type_tab[["causal"]], ev_type_tab[["structural_model"]], ev_type_tab[["descriptive"]], ev_type_tab[["audit_finding"]], ev_type_tab[["historical_case"]],
      ev_type_tab[["review"]], ev_type_tab[["other"]]), ev_type_tab[["audit_finding"]], "audit findings", "derived: hb_ev_type(causal_designation, primary_design, publication_status)",
      "Mapping rule in R/handbook/hb_evidence.R: audit = descriptive or qualitative findings from government audits or evaluations."),
  fct("FACT-5005", "6", sprintf("%d studies (%d percent) cover the United States, alone or with other countries.", n_us, round(100 * n_us / nrow(S))),
      n_us, "studies", "studies.countries"),
  fct("FACT-5006", "6", sprintf("%d findings are attributed to a package of instruments, %d to a primary instrument and %d to a single instrument; %d have no recorded attribution.",
      at[["package"]], at[["primary"]], at[["single"]], sum(is.na(Fd$instrument_attribution))),
      at[["package"]], "findings (package-attributed)", "findings.instrument_attribution", "Package findings cannot be credited to one instrument.", ex = "FIG-T09b"),
  fct("FACT-5007", "6", sprintf("%d studies have at least one finding extracted from the abstract only; %d studies are recorded as abstract-only or paywalled-not-read full text.", n_abs_st, n_ft_abs),
      n_abs_st, "studies", "findings.verification_status = abstract_reviewed; studies.full_text_availability",
      "The project brief refers to 11 abstract-only studies; the records give the counts stated here (see discrepancies)."),
  fct("FACT-5008", "6", sprintf("Publication types: %s.", paste(sprintf("%s %d", gsub("_", " ", names(pub)), as.integer(pub)), collapse = ", ")),
      pub[["journal_article"]], "journal articles", "studies.publication_status"),
  fct("FACT-5010", "6", sprintf("Of %d instrument-family x outcome-category cells, %d have no finding of any kind and %d have no causal or structural finding credited to a single instrument.", n_cells, n_nofind, n_nocausal),
      n_nocausal, "cells without instrument-level causal evidence", "computed: hb_ev_coverage(eb_finding_links)", "Coverage of the corpus, not of the literature.", ex = "FIG-T09a;FIG-T14", headline = "yes"),
  fct("FACT-5011", "6", sprintf("%d of %d instrument-family x outcome-category cells have two or more studies with causal or structural findings credited to a single instrument.", n_two, n_cells),
      n_two, "cells", "computed: hb_ev_coverage(eb_finding_links)", ex = "FIG-T09a;FIG-T14"),
  fct("FACT-5012", "6", sprintf("The curated interaction register documents %d instrument interactions: %s.", nrow(pin),
      paste(sprintf("%s %d", gsub("_", " ", names(table(pin$interaction_type))), as.integer(table(pin$interaction_type))), collapse = ", ")),
      nrow(pin), "interaction records", "curated/policy_interactions.yml", sprintf("%d of %d rest on an empirically established basis.", sum(pin$evidence_basis == "empirically_established"), nrow(pin)),
      ex = "FIG-T12", loc = "data/evidence_base/curated/policy_interactions.yml"),
  fct("FACT-5013", "6", sprintf("The curated sequencing register holds %d sequencing cases.", nrow(sq)), nrow(sq), "sequencing cases", "curated/sequencing.yml",
      "Includes IPS sequencing rules tested as hypotheses; several have no corpus evidence in either direction.", loc = "data/evidence_base/curated/sequencing.yml"),
  fct("FACT-5014", "9", sprintf("The curated institutional-case register holds %d documented institutional arrangements across %d countries or blocs.", nrow(ic), length(unique(unlist(strsplit(ic$country, "[|;, ]+"))))),
      nrow(ic), "institutional cases", "curated/institutional_cases.yml", "Cases are syntheses of one or more studies; evidence types are listed per case.", loc = "data/evidence_base/curated/institutional_cases.yml"),
  fct("FACT-5015", "2", sprintf("%d findings concern sector economics (Evidence Base pillar 'sectors'); %d are classified to the eight Chapter 2 themes.", sum(Fd$pillar == "sectors"), sum(!is.na(x$theme_ch2))),
      sum(!is.na(x$theme_ch2)), "findings", "findings.pillar; theme rules in R/handbook/hb_evidence.R"),
  fct("FACT-5016", "6", sprintf("%d findings evaluate policy tools (pillar 'tools'); %d are classified to the 13 Chapter 6 themes.", sum(Fd$pillar == "tools"), sum(!is.na(x$theme_ch6))),
      sum(!is.na(x$theme_ch6)), "findings", "findings.pillar; theme rules in R/handbook/hb_evidence.R"),
  fct("FACT-5017", "9", sprintf("%d findings concern institutions (pillar 'institutions'); %d are classified to the 11 Chapter 9 themes.", sum(Fd$pillar == "institutions"), sum(!is.na(x$theme_ch9))),
      sum(!is.na(x$theme_ch9)), "findings", "findings.pillar; theme rules in R/handbook/hb_evidence.R"))
hb_write_fragment(facts, "facts", OWNER, P)
hb_write_fragment(src, "sources", OWNER, P)

# ---- chapter briefs -------------------------------------------------------------------------------------------------
md_esc <- function(z) gsub("\\|", "/", hb_ev_clean(z))
type_counts <- function(d) { tt <- table(factor(d$evidence_type, levels = HB_EVIDENCE_TYPES)); tt <- tt[tt > 0]
  paste(sprintf("%s %d", gsub("_", " ", names(tt)), as.integer(tt)), collapse = ", ") }
fact_table <- function(ids) {
  f <- facts[facts$fact_id %in% ids, ]
  c("| Fact ID | Statement | Value | Unit | Geography | Period | Source | Location | Dataset / record | Status | Caveats |",
    "|---|---|---|---|---|---|---|---|---|---|---|",
    sprintf("| %s | %s | %s | %s | %s | %s | %s | %s | %s / %s | %s | %s |", f$fact_id, md_esc(f$statement), f$value, f$unit, f$geography, f$period,
            f$primary_source_id, md_esc(f$source_location), f$dataset, md_esc(f$record_id), f$verification_status, md_esc(f$caveats)))
}
evid_block <- function(d, n_show = 6) {
  if (!nrow(d)) return("_No findings selected._")
  show <- d[seq_len(min(n_show, nrow(d))), ]
  rows <- sprintf("| %s | %s | %s | %s | %s | %s%s | %s | %s | %s |", show$evid_id, md_esc(show$short), md_esc(paste(show$country, show$period, sep = ", ")),
                  gsub("_", " ", show$evidence_type), md_esc(hb_ev_trunc(show$intervention, 110)),
                  ifelse(show$abstract_only, "[Abstract only] ", ""), md_esc(hb_ev_trunc(show$principal_result, 330)),
                  md_esc(ifelse(nzchar(show$estimate_text), hb_ev_trunc(show$estimate_text, 200), "n/a")), md_esc(show$source_location),
                  gsub("_", " ", show$verification_status))
  c("| EVID | Study | Country, period | Evidence type | Intervention | Finding | Estimate (authors' units) | Location | Status |",
    "|---|---|---|---|---|---|---|---|---|", rows,
    if (nrow(d) > n_show) paste0("\nFurther EVID rows in this theme (full fields in the evidence registry and chapter table): ",
                                 paste(d$evid_id[-seq_len(n_show)], collapse = ", "), "."))
}
theme_section <- function(ch, th, lab, d_all) {
  cfg <- CH[[ch]]; d <- d_all[d_all[[cfg$col]] %in% th, ]
  ev_d <- d[!is.na(d$evid_id), ]; ev_d <- ev_d[order(ev_d$evid_id), ]
  contra <- ev_d[nzchar(ev_d$contrary), ]
  lims <- unique(ev_d$limitations[nzchar(ev_d$limitations)])[1:3]; lims <- lims[!is.na(lims)]
  out <- c(paste0("### ", lab), "",
           sprintf("Findings classified here: %d from %d studies (evidence types: %s). %d cited as EVID rows; %d are abstract-only. Counts describe coverage, not direction or average effect.",
                   nrow(d), length(unique(d$study_id)), type_counts(d), nrow(ev_d), sum(ev_d$abstract_only)), "")
  if (ch == "9" && nrow(ev_d)) {
    for (role in c("documented_implementation_problem", "evidence_on_alternative_arrangements", "documented_experience")) {
      rr <- ev_d[ev_d$ch9_role == role, ]
      if (!nrow(rr)) next
      out <- c(out, paste0("**", c(documented_implementation_problem = "Documented implementation problems",
                                   evidence_on_alternative_arrangements = "Evidence on the effectiveness of alternative arrangements",
                                   documented_experience = "Other documented institutional experience")[[role]], "**"), "", evid_block(rr, 4), "")
    }
  } else out <- c(out, "**Principal findings and representative studies**", "", evid_block(ev_d), "")
  if (nrow(contra)) out <- c(out, "**Contradictory or qualifying evidence** (machine-matched by theme and outcome category; check before use)", "",
                             sprintf("- %s (%s): %s", contra$evid_id[1:min(4, nrow(contra))], md_esc(contra$short[1:min(4, nrow(contra))]),
                                     md_esc(hb_ev_trunc(contra$contrary[1:min(4, nrow(contra))], 300))), "")
  if (length(lims)) out <- c(out, "**Limits to generalization** (from the cited studies' recorded limitations)", "",
                             paste0("- ", md_esc(hb_ev_trunc(lims, 280))), "")
  out
}
exhibit_lines <- function(ch) {
  base <- c(
    `2` = "- No figure is assigned to Chapter 2. FIG-S12 (learning, spillovers and resilience) is owned by the `sectors` producer and draws on the same Evidence Base findings.",
    `6` = paste0("- FIG-T09a `figures/tools/FIG-T09a.png`: evidence coverage by instrument family and outcome, single-instrument findings (available).\n",
                 "- FIG-T09b `figures/tools/FIG-T09b.png`: coverage by package-attributed findings (available).\n",
                 "- FIG-T10 `figures/tools/FIG-T10.png`: selected additionality estimates, dot-range by unit panel, no pooled line (available).\n",
                 "- FIG-T11 `figures/tools/FIG-T11.png`: selected productivity, learning and competitiveness estimates (available).\n",
                 "- FIG-T12 `figures/tools/FIG-T12.png`: documented complementarities, substitutions and conflicts (available).\n",
                 "- FIG-T14 `figures/tools/FIG-T14.png`: empirical evidence gaps by instrument family and outcome (available)."),
    `9` = "- No figure is assigned to Chapter 9 (the Institutions figure suite I01-I12 belongs to the `institutions` producer).")
  tabs <- list(
    `2` = "- `tables/ch02_findings.csv`: every Chapter 2 finding with theme, full reference, method, evidence type, finding, estimates, limitations, qualifying evidence, locator and status (EVID id where cited).",
    `6` = c("- `tables/ch06_findings_by_theme.csv`: every Chapter 6 finding with the same fields.",
            "- `tables/ch06_evidence_coverage.csv` (T09/T14 data) and `ch06_evidence_coverage_by_instrument.csv`: studies/findings by family or instrument x outcome category, split single-instrument versus package.",
            "- `tables/ch06_additionality_estimates.csv`, `ch06_productivity_estimates.csv`: all effect estimates on investment and on productivity/competitiveness outcomes, authors' units.",
            "- `tables/ch06_policy_interactions.csv` (T12 data), `ch06_sequencing_cases.csv`: curated interaction and sequencing registers with source ids.",
            "- `tables/ch06_documented_evidence_gaps.csv`: gaps documented in RESEARCH_GAPS_AND_PRIORITIES.md, with section locators."),
    `9` = c("- `tables/ch09_findings.csv`: every Chapter 9 finding with theme, role (implementation problem / alternative arrangements / other experience) and full fields.",
            "- `tables/ch09_institutional_cases.csv`: 46 curated institutional arrangements (governance, agencies, coordination, accountability, outcomes, evidence type, source ids)."))
  c(base[[ch]], tabs[[ch]])
}
scope <- list(
  `2` = c("What does empirical research say about the economic mechanisms that motivate sector-specific industrial policy: learning and knowledge spillovers, dynamic comparative advantage, manufacturing-innovation linkages, scale and scope economies, supply-chain disruption propagation, the costs of self-sufficiency, specialization versus redundancy, and environmental externalities in deployment?",
          "Definitions: a finding is one coded result from one study (Evidence Base `findings` table). Chapter 2 draws on findings in the Evidence Base pillar `sectors` (mechanism and market evidence rather than instrument evaluations). Themes are assigned by ordered keyword and outcome rules (R/handbook/hb_evidence.R, `hb_ev_classify_ch2`); each finding has one theme.",
          "This chapter summarises research results. It is not organised around, and does not test, any NEIS claim."),
  `6` = c("What does the evaluation literature in the Evidence Base find about the effects of industrial policy instruments on investment, productivity, innovation, scale, public finance, trade, and the other 13 themes in the brief?",
          "Definitions: Chapter 6 uses findings in the Evidence Base pillar `tools`. Instrument attribution follows the Evidence Base: 'single' and 'primary' findings are credited to one instrument; 'package' findings are never assigned to a single instrument. Themes are assigned by ordered rules (`hb_ev_classify_ch6`); each finding has one theme.",
          "Evidence types: causal (experimental or quasi-experimental), structural_model (structural econometric or calibrated/simulation model; the method column says which), descriptive (descriptive or associational statistics), audit_finding (descriptive or qualitative findings from government audits and evaluations), historical_case (qualitative case evidence), review, other (theory)."),
  `9` = c("What do empirical studies and documented institutional experience show about how institutional design affects the delivery of industrial policy, across the 11 themes in the brief, in the United States and elsewhere?",
          "Definitions: Chapter 9 uses findings in the Evidence Base pillar `institutions` plus the curated institutional-case register. Each cited finding carries a role: documented implementation problem (audit, descriptive or case evidence of a problem in a programme), evidence on the effectiveness of alternative arrangements (causal or structural evidence, or explicit comparison of arrangements), or other documented experience.",
          "No institution is ranked or assessed for performance; findings are reported as the studies report them."))
patterns <- list(
  `2` = function(d) c(sprintf("- Evidence types differ sharply by theme: %s.", paste(vapply(names(HB_EV_CH2_THEMES), function(th) {
          dd <- d[d$theme_ch2 %in% th, ]; sprintf("%s: %d causal of %d", HB_EV_CH2_THEMES[[th]], sum(dd$evidence_type == "causal"), nrow(dd)) }, ""), collapse = "; ")),
          "- Disruption-propagation evidence is mainly quasi-experimental firm-level work (natural disasters, input shocks); learning-rate evidence is mainly descriptive or associational except semiconductor and battery structural estimates.",
          "- Nuclear construction-cost evidence is descriptive and contested (France versus US experience; audited versus reconstructed costs)."),
  `6` = function(d) c(sprintf("- Causal findings by theme: %s.", paste(vapply(names(HB_EV_CH6_THEMES), function(th) {
          dd <- d[d$theme_ch6 %in% th, ]; sprintf("%s %d of %d", HB_EV_CH6_THEMES[[th]], sum(dd$evidence_type == "causal"), nrow(dd)) }, ""), collapse = "; ")),
          sprintf("- %d of %d instrument-family x outcome cells have no causal or structural single-instrument finding (FIG-T14).", n_nocausal, n_cells),
          "- US evidence on 2021-2022 legislation (IRA, IIJA, CHIPS) is mostly descriptive, modelled or audit-based; quasi-experimental US evidence concentrates on older instruments (bonus depreciation, SBIR, Million Dollar Plants, Ex-Im lapse)."),
  `9` = function(d) c(sprintf("- Roles of cited findings: %s.", paste(sprintf("%s %d", gsub("_", " ", names(table(d$ch9_role[!is.na(d$evid_id)]))), as.integer(table(d$ch9_role[!is.na(d$evid_id)]))), collapse = ", ")),
          sprintf("- Evidence types across Chapter 9 findings: %s.", type_counts(d)),
          "- Much of the US institutional evidence is GAO and Inspector General audit material (documented implementation problems); comparative evidence on alternative arrangements is mostly from other countries or older US programmes."))
caveat_common <- c(
  "- Every finding is AI-extracted. The best status available is AI source-checked (a second AI pass against the source); nothing is researcher-verified. Draft and abstract-only findings are marked.",
  "- Theme assignment is rule-based (keywords in the research question plus outcome and instrument codes). Borderline findings may sit in a neighbouring theme; the chapter tables list every classified finding so an author can re-sort.",
  "- 'Contradictory or qualifying evidence' entries are machine-matched (same theme and outcome category, different recorded direction). They are leads, not adjudicated contradictions.",
  "- No pooled effects and no counts of favourable versus adverse findings are reported; directions are kept per finding in the tables (`direction_as_coded`) for reference only.",
  sprintf("- Abstract-only: %d findings in %d studies were read from the abstract only; the brief's figure of 11 abstract-only studies does not match the records (RESEARCH_GAPS_AND_PRIORITIES.md section 5 lists 12 priority studies).", sum(Fd$verification_status == "abstract_reviewed"), n_abs_st),
  "- The corpus is a targeted review (241 studies) built for NEIS questions; it over-represents clean-energy, semiconductor and US/EU/China evidence and is not a systematic census.")
ch_status <- c(`2` = "partial", `6` = "ready for drafting", `9` = "partial")
ch_status_reason <- c(`2` = "sector-economics corpus is thin on manufacturing-innovation linkages and environmental deployment themes",
                      `6` = "all 13 themes populated; T09-T12, T14 available",
                      `9` = "several themes rest mainly on audits and single-country cases")
for (ch in names(CH)) {
  cfg <- CH[[ch]]; d <- x[x$chapter %in% ch, ]
  fids <- switch(ch, `2` = c("FACT-5000", "FACT-5001", "FACT-5003", "FACT-5015"),
                 `6` = c("FACT-5000", "FACT-5001", "FACT-5002", "FACT-5003", "FACT-5004", "FACT-5005", "FACT-5006", "FACT-5007", "FACT-5008", "FACT-5010", "FACT-5011", "FACT-5012", "FACT-5013", "FACT-5016"),
                 `9` = c("FACT-5000", "FACT-5001", "FACT-5004", "FACT-5014", "FACT-5017"))
  lines <- c(paste0("# ", cfg$title), sprintf("_Snapshot %s · producer %s · status: %s (%s)_", SNAP, OWNER, ch_status[[ch]], ch_status_reason[[ch]]), "",
             "## Chapter scope", "", paste0("- ", scope[[ch]]), "",
             "## Key facts", "", fact_table(fids), "",
             "## Empirical research", "",
             sprintf("Each row below is an EVID record (registries/fragments/evidence_evidence.csv) cross-referenced to the Evidence Base study and finding ids, with the full reference in the bibliography (SRC id = study). The registry rows also carry research question, outcome definition, limitations, attribution and qualifying evidence. Full detail for all %d classified findings: `tables/%s`.", nrow(d), cfg$table), "")
  for (th in names(cfg$themes)) lines <- c(lines, theme_section(ch, th, cfg$themes[[th]], d))
  if (ch == "9") lines <- c(lines, "### Curated institutional cases", "",
                            sprintf("The Evidence Base also holds %d curated institutional cases (`tables/ch09_institutional_cases.csv`), each summarising governance structure, agencies, decision authority, coordination mechanism, capacity requirements, accountability, outcomes, recorded successes and failures, and evidence type, with source study and finding ids. The `us_transferability` field in that register is the Evidence Base's own judgement and should be treated as interpretation, not as a finding.", nrow(ic)), "")
  lines <- c(lines, "## Exhibits", "", exhibit_lines(ch), "", "## Relevant patterns", "", patterns[[ch]](d), "",
             "## Caveats and outstanding questions", "", caveat_common,
             switch(ch,
               `2` = "- The Evidence Base pillar `sectors` has few findings on manufacturing-innovation linkages and on deployment externalities as such; related tool evaluations sit in Chapter 6 (innovation, demand creation and scale).",
               `6` = c("- FIG-T10 and FIG-T11 show hand-selected estimates that share units within a panel; every other estimate is in the chapter tables. Selection is documented in the script (T10_SPEC, T11_SPEC).",
                       "- Evidence on the 2025 OBBBA rollback and the 2021-22 statutes is early and mostly descriptive; IPS 0.10.0 (draft PR #420) is not part of this snapshot."),
               `9` = "- The `us_transferability` text in curated cases and in study quality records is Evidence Base interpretation; quote it only as such."))
  writeLines(enc2utf8(lines), file.path(P$chapters, cfg$file), useBytes = TRUE)
}
cat("Done: chapters, tables, figures and fragments written to ", P$pack, "\n", sep = "")
