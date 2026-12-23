# US Industrial Policy Handbook 2027 research pack: producer "tools" (chapters 5, 7 and 8).
#
# Builds exhibits FIG-T01..T08, T13 and I10, the chapter briefs 05/07/08, one instrument profile per IPS instrument,
# the ch05/ch07/ch08 analytical tables and the tools registry fragments (facts, evidence, sources).
# Inputs (all read-only, snapshot 2026-12-14, origin/main a8074fc2):
#   config/industrial_policy/*.csv                IPS taxonomy 0.9.0 (instruments, constraints, fit tables)
#   config/evidence_base/*.csv, data/evidence_base Evidence Base (studies YAML, curated interactions)
#   data/institutional_atlas, outputs/institutional_atlas/tables   Institutional Atlas v0.2
#   data/reference/industrial_policy/<iso3>/records.yml            IPS country record sets (names/examples only)
#   outputs/federal_spending/*.csv.gz             federal spending tracker snapshot (built 2026-12-07 from 96a00f15)
# Never uses IPS strength/intensity scores, postures, composite scores or recommendations. Fiscal measures are never
# added across ledgers.
#
# Usage (from the repo root): Rscript scripts/76_handbook_tool_exhibits.R

script_dir <- local({
  fa <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  if (length(fa)) dirname(normalizePath(sub("^--file=", "", fa[1]), winslash = "/")) else file.path(getwd(), "scripts")
})
source(file.path(script_dir, "utils", "handbook_io.R"))
root <- hb_find_root(); P <- hb_paths(root); hb_source_engine(root)
source(file.path(root, "R", "handbook", "hb_tools.R"))
suppressPackageStartupMessages({ library(ggplot2) })
for (p in c("yaml")) if (!requireNamespace(p, quietly = TRUE)) stop("Package '", p, "' is required.")
R <- hb_renderer(P)
OWNER <- "tools"; SCRIPT <- "scripts/76_handbook_tool_exhibits.R"; SNAP <- "2026-12-14"
US <- "United States (federal)"

rd <- function(...) hb_read_csv(file.path(root, ...))
rdgz <- function(f) utils::read.csv(gzfile(file.path(root, "outputs", "federal_spending", f)), stringsAsFactors = FALSE,
                                    na.strings = c("", "NA"))
ryaml <- function(f) yaml::read_yaml(f, handlers = list(int = as.numeric))
# File date = last commit date of the file in this checkout (falls back to the file's modification date).
fdate <- function(rel) {
  out <- tryCatch(suppressWarnings(system2("git", c("-C", shQuote(root), "log", "-1", "--format=%cs", "--", shQuote(rel)), stdout = TRUE, stderr = FALSE)),
                  error = function(e) character())
  if (length(out) && nzchar(out[1])) out[1] else format(file.info(file.path(root, rel))$mtime, "%Y-%m-%d")
}
wtab <- function(df, name) { hb_write_csv(df, file.path(P$tables, name)); invisible(name) }
num <- function(x) suppressWarnings(as.numeric(x))

# ------------------------------------------------------------------------------------------------------------------
# Registries: sources, facts, evidence
# ------------------------------------------------------------------------------------------------------------------
SRC <- hb_empty(HB_SRC_COLS)
add_src <- function(id, ...) { SRC <<- rbind(SRC, hb_rows(HB_SRC_COLS, src_id = id, ...)); id }
FACTS <- hb_empty(HB_FACT_COLS)
fact_next <- c(`5` = 3000L, `7` = 3100L, `8` = 3300L)
add_fact <- function(chapter, statement, value = "", unit = "", period = "", src = "", loc = "", dataset = "", record = "",
                     status = "repository_computed", caveats = "", exhibits = "", headline = FALSE, geography = US) {
  ch <- as.character(chapter); id <- sprintf("FACT-%04d", fact_next[[ch]]); fact_next[[ch]] <<- fact_next[[ch]] + 1L
  stopifnot(fact_next[["5"]] <= 3100L, fact_next[["7"]] <= 3300L, fact_next[["8"]] <= 4000L)
  FACTS <<- rbind(FACTS, hb_rows(HB_FACT_COLS, fact_id = id, chapter = ch, statement = statement, value = value, unit = unit,
                                 geography = geography, period = period, primary_source_id = src, source_location = loc,
                                 dataset = dataset, record_id = record, verification_status = status, caveats = caveats,
                                 exhibit_ids = paste(exhibits, collapse = ";"), headline = if (headline) "TRUE" else "FALSE"))
  id
}
EVID <- hb_empty(HB_EVID_COLS)

d_tracker <- "2026-12-07"   # build date in outputs/federal_spending/README.md
d_atlas <- fdate("outputs/institutional_atlas/tables/programs.csv")
d_ips <- fdate("config/industrial_policy/instruments.csv")
d_eb <- fdate("data/evidence_base/curated/policy_interactions.yml")

S_USA_ACCT <- add_src("SRC-3000", type = "dataset", author = "U.S. Department of the Treasury, Bureau of the Fiscal Service", year = "2026",
  title = "USAspending.gov custom account data: File A (account balances) and File B (object class by program activity), FY2018-FY2025",
  publisher = "USAspending.gov", url = "https://www.usaspending.gov/download_center/custom_account_data", accessed = "2026-11-28",
  locator_note = "File A budget_authority_appropriated_amount; File B obligations_incurred and gross_outlay_amount_FYB_to_period_end at period 12; agencies DOE, EPA, Commerce, DOT, Interior, USDA, Treasury, GSA, HUD, Ex-Im, DoD DPA",
  license = "Public domain (U.S. government work)", bibtex_key = "usaspending_account_2026",
  neis_dataset = paste0("NEIS federal spending tracker, outputs/federal_spending/ledger_cells.csv.gz (built ", d_tracker, " from 96a00f15); method docs/federal-spending-tracker-methodology.md"),
  notes = "Pulled by scripts/47; classified to technology x stage x instrument archetype by config/federal_spending/program_map.csv (shares are often assumptions).")
S_USA_AWD <- add_src("SRC-3001", type = "dataset", author = "U.S. Department of the Treasury, Bureau of the Fiscal Service", year = "2026",
  title = "USAspending.gov prime award and transaction data (loans: face value and original subsidy cost; File C award financial)",
  publisher = "USAspending.gov", url = "https://api.usaspending.gov/", accessed = "2026-11-28",
  locator_note = "Award search and transactions endpoints; assistance listings 81.126 (DOE LPO/ATVM), USDA 10.850/10.859, Ex-Im; face value from each award's latest non-zero transaction",
  license = "Public domain (U.S. government work)", bibtex_key = "usaspending_awards_2026",
  neis_dataset = paste0("NEIS federal spending tracker, ledger_cells.csv.gz ledgers loan_face_value and loan_subsidy_cost; awards_classified.csv.gz (built ", d_tracker, ")"),
  notes = "USAspending restates face value on every modification; the tracker keeps the latest non-zero transaction (methodology section 2b).")
S_OTA <- add_src("SRC-3002", type = "dataset", author = "U.S. Department of the Treasury, Office of Tax Analysis", year = "2026",
  title = "Tax Expenditures, FY2020-FY2027 editions (Table 1 revenue loss; Table 5 outlays)", publisher = "U.S. Department of the Treasury",
  url = "https://home.treasury.gov/policy-issues/tax-policy/tax-expenditures", accessed = "2026-11-28",
  locator_note = "Table 1 (estimates of total income tax expenditures) and Table 5 (outlay effects) of each edition; energy lines",
  license = "Public domain (U.S. government work)", bibtex_key = "treasury_ota_te_2026",
  neis_dataset = "NEIS federal spending tracker, tax_expenditures.csv.gz and ledger_cells.csv.gz (first-year estimate of each edition; latest edition for projections); technology splits from config/federal_spending/tax_expenditure_map.csv (assumed shares)",
  notes = "Each edition's first year is the nearest-to-actual estimate; later years are projections; estimates are not additive across provisions.")
S_IIJA <- add_src("SRC-3003", type = "statute", author = "U.S. Congress", year = "2021", title = "Infrastructure Investment and Jobs Act, Public Law 117-58",
  publisher = "U.S. Government Publishing Office", url = "https://www.govinfo.gov/content/pkg/PLAW-117publ58/html/PLAW-117publ58.htm", accessed = "2026-12-13",
  locator_note = "Divisions D (energy) and J (appropriations); DEFC Z and 1 identify IIJA money in USAspending", license = "Public domain", bibtex_key = "pl117_58",
  neis_dataset = "Institutional Atlas source pl_117_58; tracker legislation rule DEFC Z/1", notes = "Atlas source_id pl_117_58")
S_IRA <- add_src("SRC-3004", type = "statute", author = "U.S. Congress", year = "2022", title = "Inflation Reduction Act of 2022, Public Law 117-169",
  publisher = "U.S. Government Publishing Office", url = "https://www.govinfo.gov/bulkdata/PLAW/117/public/PLAW-117publ169.xml", accessed = "2026-12-13",
  locator_note = "Title I subtitle D (energy tax credits, secs. 13101-13801); Title V (secs. 50141-50153 DOE loans and grants)", license = "Public domain", bibtex_key = "pl117_169",
  neis_dataset = "Institutional Atlas source pl_117_169", notes = "Atlas source_id pl_117_169")
S_CHIPS <- add_src("SRC-3005", type = "statute", author = "U.S. Congress", year = "2022", title = "CHIPS Act of 2022 / CHIPS and Science Act, Public Law 117-167",
  publisher = "U.S. Government Publishing Office", url = "https://www.govinfo.gov/bulkdata/PLAW/117/public/PLAW-117publ167.xml", accessed = "2026-12-13",
  locator_note = "Div. A sec. 102 (CHIPS for America Fund); Div. B (authorizations)", license = "Public domain", bibtex_key = "pl117_167",
  neis_dataset = "Institutional Atlas source pl_117_167", notes = "Atlas source_id pl_117_167")
S_OBBBA <- add_src("SRC-3006", type = "statute", author = "U.S. Congress", year = "2025", title = "Public Law 119-21 (reconciliation act of 4 July 2025, 'One Big Beautiful Bill Act')",
  publisher = "U.S. Government Publishing Office", url = "https://www.govinfo.gov/bulkdata/PLAW/119/public/PLAW-119publ21.xml", accessed = "2026-12-13",
  locator_note = "Title VII subtitle A (energy tax credit changes); sec. 60001-60026 (rescissions of unobligated IRA balances); sec. 50403", license = "Public domain", bibtex_key = "pl119_21",
  neis_dataset = "Institutional Atlas source pl_119_21", notes = "Atlas source_id pl_119_21")
S_GAO <- add_src("SRC-3007", type = "report", author = "U.S. Government Accountability Office", year = "2026",
  title = "GAO-26-109087: Department of Energy IIJA and IRA funding status (obligations and disbursements through 30 September 2025)",
  publisher = "GAO", url = "https://files.gao.gov/reports/GAO-26-109087/index.html", accessed = "2026-11-28",
  locator_note = "Funding status tables (IIJA and IRA budget authority, obligations, disbursements); cited in tracker methodology section 3",
  license = "Public domain", bibtex_key = "gao_26_109087", neis_dataset = "Validation benchmark, docs/federal-spending-tracker-methodology.md section 3",
  notes = "Title paraphrased from the tracker methodology; confirm exact report title.")
S_ATLAS <- add_src("SRC-3008", type = "dataset", author = "NEIS Center", year = "2026", title = "US Institutional Atlas v0.2 (programs, crosswalks, coverage tables)",
  publisher = "NEIS Center (internal repository)", url = "", accessed = SNAP,
  locator_note = "data/institutional_atlas/programs.yml; crosswalks/program_instrument.csv, program_sector_node.csv, program_appropriations.csv; outputs/institutional_atlas/tables/*.csv",
  license = "internal", bibtex_key = "neis_atlas_v02", neis_dataset = paste0("Institutional Atlas v0.2 (PR #421), tables dated ", d_atlas),
  notes = "Analytical dataset; each program record cites its own primary sources (Atlas source_id), registered separately where used.")
S_IPS <- add_src("SRC-3009", type = "dataset", author = "NEIS Center", year = "2026", title = "Industrial Policy Strength (IPS) taxonomy, methodology 0.9.0: instruments, constraints, instrument-constraint fit",
  publisher = "NEIS Center (internal repository)", url = "", accessed = SNAP,
  locator_note = "config/industrial_policy/instruments.csv, constraints.csv, constraint_families.csv, fit_instrument_constraint.csv",
  license = "internal", bibtex_key = "neis_ips_taxonomy", neis_dataset = paste0("IPS taxonomy files dated ", d_ips),
  notes = "Taxonomy judgements (fit rationales are review_status draft). Strength and intensity scores are not used.")
S_IPSREC <- add_src("SRC-3010", type = "dataset", author = "NEIS Center", year = "2026", title = "IPS country policy record sets (G20 members and EU layer), December 2026",
  publisher = "NEIS Center (internal repository)", url = "", accessed = SNAP,
  locator_note = "data/reference/industrial_policy/<iso3>/records.yml (policy_name, instrument_archetype, status)",
  license = "internal", bibtex_key = "neis_ips_records", neis_dataset = "IPS record sets (reviewed sets PR #384/#404); names and archetypes only",
  notes = "Records fold GTA NIPO and IEA PAMS entries; each record lists its own source_ids.")
S_EB <- add_src("SRC-3011", type = "dataset", author = "NEIS Center", year = "2026", title = "Industrial Policy Evidence Base v0.1 (studies, findings, curated interactions)",
  publisher = "NEIS Center (internal repository)", url = "", accessed = SNAP,
  locator_note = "data/evidence_base/studies/*.yml; data/evidence_base/curated/policy_interactions.yml; docs/evidence_base/INSTRUMENT_EFFECTIVENESS_REVIEW.md",
  license = "internal", bibtex_key = "neis_evidence_base", neis_dataset = paste0("Evidence Base (PR #413), files dated ", d_eb),
  notes = "AI-extracted; source_checked = AI second pass, not researcher verification.")
S_RMI <- add_src("SRC-3012", type = "dataset", author = "RMI", year = "2022", title = "RMI legislation provisions table (IIJA, IRA, CHIPS provision amounts)",
  publisher = "RMI", url = "", accessed = "2026-12-13", locator_note = "config/federal_spending/legislation_provisions.csv (RMI22-### provision ids)",
  license = "internal", bibtex_key = "rmi_provisions_2022", neis_dataset = "NEIS federal spending tracker statutory_cells.csv.gz",
  notes = "Atlas source_id repo_rmi_legislation_provisions. CHIPS amounts are authorizations; IIJA/IRA amounts are appropriations; tax credits are 2022 JCT scores; predates P.L. 119-21.")

# Atlas primary sources (registered on first use) and Evidence Base studies (registered on first use).
atlas_sources <- rd("data", "institutional_atlas", "sources", "sources.csv")
atlas_src_map <- character(); atlas_next <- 3100L
atlas_src <- function(source_id) {
  source_id <- trimws(strsplit(source_id, ";", fixed = TRUE)[[1]][1])
  if (is.na(source_id) || !nzchar(source_id)) return(S_ATLAS)
  if (source_id %in% names(atlas_src_map)) return(atlas_src_map[[source_id]])
  r <- atlas_sources[atlas_sources$source_id == source_id, , drop = FALSE]
  if (!nrow(r)) return(S_ATLAS)
  id <- sprintf("SRC-%04d", atlas_next); atlas_next <<- atlas_next + 1L; stopifnot(atlas_next < 3500L)
  add_src(id, type = r$source_type[1], author = r$publisher[1], year = substr(r$date_published[1], 1, 4), title = r$title[1],
          publisher = r$publisher[1], url = r$url[1], accessed = r$date_accessed[1], locator_note = r$note[1],
          license = r$licence[1], bibtex_key = gsub("[^a-z0-9]", "_", tolower(source_id)),
          neis_dataset = "Institutional Atlas v0.2 source register (data/institutional_atlas/sources/sources.csv)",
          notes = paste0("Atlas source_id ", source_id))
  atlas_src_map[[source_id]] <<- id; id
}
eb_src_map <- character(); eb_next <- 3500L

# ==================================================================================================================
# CHAPTER 5. The industrial policy toolkit
# ==================================================================================================================
message("Chapter 5: instrument taxonomy and profiles")
inst <- rd("config", "industrial_policy", "instruments.csv")
cons <- rd("config", "industrial_policy", "constraints.csv")
cfam <- rd("config", "industrial_policy", "constraint_families.csv")
fit <- rd("config", "industrial_policy", "fit_instrument_constraint.csv")
xw <- rd("config", "evidence_base", "instrument_crosswalk.csv")
efam <- rd("config", "evidence_base", "instrument_families.csv")
ebtech <- rd("config", "evidence_base", "technologies.csv")
blank_na <- function(d) { d[] <- lapply(d, function(x) if (is.character(x)) ifelse(is.na(x), "", x) else x); d }
inst <- blank_na(inst); fit <- blank_na(fit)
inst$family_id <- hb_tools_family_map(xw, inst$instrument_id)
inst$family_source <- hb_tools_family_source(xw, inst$instrument_id)
fam_label <- c(stats::setNames(efam$label, efam$family_id), other = "Other / administration")
inst$family <- unname(fam_label[inst$family_id])
split_semi <- function(x) { x <- ifelse(is.na(x), "", x); lapply(strsplit(x, ";", fixed = TRUE), trimws) }

# Atlas programs and their instruments
progs <- rd("outputs", "institutional_atlas", "tables", "programs.csv")
pinst <- rd("data", "institutional_atlas", "crosswalks", "program_instrument.csv")
roles <- rd("data", "institutional_atlas", "crosswalks", "institution_program_role.csv")
insts <- rd("outputs", "institutional_atlas", "tables", "institutions.csv")
pinst$program_name <- progs$name[match(pinst$program_id, progs$program_id)]
pinst$status <- progs$implementation_status[match(pinst$program_id, progs$program_id)]
admin <- roles[roles$role %in% c("administrator", "financier", "allocator", "regulator", "purchaser"), ]
admin$inst_name <- insts$name[match(admin$actor_id, insts$institution_id)]
admin$inst_name[is.na(admin$inst_name)] <- admin$actor_id[is.na(admin$inst_name)]
prog_admin <- tapply(admin$inst_name, admin$program_id, function(x) paste(unique(x), collapse = "; "))
pinst$administering <- unname(prog_admin[pinst$program_id]); pinst$administering[is.na(pinst$administering)] <- ""
pinst$eligibility <- progs$eligibility[match(pinst$program_id, progs$program_id)]
ch05_us <- pinst[order(pinst$instrument_id, pinst$primacy, pinst$program_id),
                 c("instrument_id", "program_id", "program_name", "primacy", "financial_form", "status", "administering", "eligibility", "source_id", "source_location", "verification_status")]
wtab(ch05_us, "ch05_instrument_us_programs.csv")

# International applications: IPS record sets (names and archetypes only; never scores)
rec_dirs <- setdiff(list.dirs(file.path(root, "data", "reference", "industrial_policy"), full.names = FALSE, recursive = FALSE), c("us_pilot", "pilot"))
intl <- do.call(rbind, lapply(rec_dirs, function(d) {
  f <- file.path(root, "data", "reference", "industrial_policy", d, "records.yml"); if (!file.exists(f)) return(NULL)
  y <- ryaml(f)[["records"]]
  do.call(rbind, lapply(y, function(r) data.frame(country = toupper(d), policy_id = r[["policy_id"]] %||% "", policy_name = r[["policy_name"]] %||% "",
                                                 instrument_id = r[["instrument_archetype"]] %||% "", status = r[["status"]] %||% "",
                                                 announcement_date = as.character(r[["announcement_date"]] %||% ""),
                                                 record_status = r[["record_status"]] %||% "", stringsAsFactors = FALSE)))
}))
intl <- intl[nzchar(intl$instrument_id), ]
intl <- intl[order(intl$instrument_id, intl$country, intl$policy_id), ]
wtab(intl, "ch05_instrument_international_records.csv")

# Evidence Base findings mapped to IPS instruments
study_files <- list.files(file.path(root, "data", "evidence_base", "studies"), pattern = "[.]yml$", full.names = TRUE)
ebf <- do.call(rbind, lapply(study_files, function(f) hb_tools_flatten_study(ryaml(f))))
eb2ips <- stats::setNames(xw$ips_instrument_id, xw$eb_instrument_id)
map_ips <- function(ids) { v <- unlist(strsplit(ids, ";", fixed = TRUE)); v <- v[nzchar(v)]
  u <- ifelse(v %in% inst$instrument_id, v, unname(eb2ips[v])); unique(u[!is.na(u) & nzchar(u)]) }
ebf$ips_primary <- vapply(ebf$primary_instrument, function(x) paste(map_ips(x), collapse = ";"), "")
ebf$ips_all <- vapply(ebf$instrument_ids, function(x) paste(map_ips(x), collapse = ";"), "")
ebf$evidence_type <- hb_tools_eb_type(ebf$causal_designation)
ebf$evidence_type[is.na(ebf$evidence_type)] <- "other"
ebf$status_hb <- hb_tools_eb_status(ebf$verification_status)
ebf_long <- do.call(rbind, lapply(seq_len(nrow(ebf)), function(i) {
  ids <- unique(c(strsplit(ebf$ips_primary[i], ";")[[1]], strsplit(ebf$ips_all[i], ";")[[1]])); ids <- ids[nzchar(ids)]
  if (!length(ids)) return(NULL)
  data.frame(instrument_id = ids, finding_id = ebf$finding_id[i], is_primary = ids %in% strsplit(ebf$ips_primary[i], ";")[[1]], stringsAsFactors = FALSE)
}))
cov <- merge(ebf_long, ebf[, c("finding_id", "study_id", "evidence_type", "status_hb", "country", "technologies", "relevance", "causal_designation")], by = "finding_id")
ev_cov <- as.data.frame.matrix(table(cov$instrument_id, factor(cov$evidence_type, levels = HB_EVIDENCE_TYPES)))
ev_cov$instrument_id <- rownames(ev_cov); ev_cov$n_findings <- rowSums(ev_cov[, HB_EVIDENCE_TYPES])
ev_cov$n_studies <- as.integer(tapply(cov$study_id, cov$instrument_id, function(x) length(unique(x)))[ev_cov$instrument_id])
ev_cov$n_us_findings <- as.integer(tapply(cov$country == "USA", cov$instrument_id, sum)[ev_cov$instrument_id])

# Evidence pointers: up to 3 findings per instrument, ranked by (AI source-checked, causal/structural design, high relevance,
# US case, primary instrument). This ranks evidence QUALITY OF RECORD for pointing, never effectiveness.
rank_key <- function(d) order(-(d$status_hb == "ai_source_checked"), -(d$evidence_type == "causal"), -(d$evidence_type == "structural_model"),
                              -(d$relevance == "high"), -(d$country == "USA"), -d$is_primary, d$finding_id)
ptr <- do.call(rbind, lapply(inst$instrument_id, function(i) {
  d <- cov[cov$instrument_id == i, , drop = FALSE]; if (!nrow(d)) return(NULL)
  d <- d[rank_key(d), , drop = FALSE]; d <- d[!duplicated(d$study_id), , drop = FALSE]; utils::head(d, 3)
}))
ptr$evid_id <- sprintf("EVID-%04d", 3000L + seq_len(nrow(ptr)) - 1L); stopifnot(nrow(ptr) <= 100)
pt <- merge(ptr[, c("evid_id", "instrument_id", "finding_id")], ebf, by = "finding_id", sort = FALSE)
pt <- pt[order(pt$evid_id), ]
for (k in seq_len(nrow(pt))) {
  sid <- pt$study_id[k]
  if (!sid %in% names(eb_src_map)) {
    id <- sprintf("SRC-%04d", eb_next); eb_next <- eb_next + 1L
    add_src(id, type = "study", author = gsub(";", " and ", pt$authors[k]), year = pt$year[k], title = pt$title[k], publisher = pt$journal[k],
            url = ifelse(nzchar(pt$doi[k]), paste0("https://doi.org/", pt$doi[k]), pt$url[k]), accessed = SNAP,
            locator_note = "See finding-level location in the evidence registry", license = "", bibtex_key = sid,
            neis_dataset = "Industrial Policy Evidence Base (data/evidence_base/studies)", notes = paste0("Evidence Base study_id ", sid))
    eb_src_map[[sid]] <- id
  }
}
pt$src_id <- unname(eb_src_map[pt$study_id])
EVID <- hb_rows(HB_EVID_COLS, evid_id = pt$evid_id, chapter = "5", theme = paste0("instrument:", pt$instrument_id), eb_study_id = pt$study_id,
                eb_finding_id = pt$finding_id, citation = hb_tools_cite(pt$authors, pt$year, pt$title, pt$journal, pt$doi),
                research_question = pt$research_question, intervention = pt$program, country = pt$country, sector = pt$technologies,
                period = pt$study_period, method = paste0(pt$primary_design, " (", pt$causal_designation, ")"),
                evidence_type = pt$evidence_type, finding = pt$principal_result, effect_estimate = pt$estimate, outcome = pt$outcome_id,
                limitations = pt$limitations,
                contradictory = "Not assessed in Ch5 (pointer only); see Ch6 and the Evidence Base contradictions register (docs/evidence_base/INSTRUMENT_EFFECTIVENESS_REVIEW.md section 7).",
                location = pt$source_location, source_id = pt$src_id, verification_status = pt$status_hb)
ch05_ptr <- pt[, c("evid_id", "instrument_id", "study_id", "finding_id", "country", "technologies", "evidence_type", "causal_designation", "outcome_id", "principal_result", "estimate", "source_location", "status_hb")]
wtab(ch05_ptr, "ch05_instrument_evidence_pointers.csv")
wtab(ev_cov[, c("instrument_id", "n_studies", "n_findings", "n_us_findings", HB_EVIDENCE_TYPES)], "ch05_instrument_evidence_coverage.csv")

# Curated interactions (Evidence Base INT-xxx) mapped to IPS instruments
ints <- ryaml(file.path(root, "data", "evidence_base", "curated", "policy_interactions.yml"))[["policy_interactions"]]
ints_df <- do.call(rbind, lapply(ints, function(x) data.frame(interaction_id = x[["interaction_id"]], a = x[["intervention_a"]], b = x[["intervention_b"]],
  type = x[["interaction_type"]], basis = x[["evidence_basis"]], outcome = x[["outcome_affected"]] %||% "", context = x[["context"]] %||% "",
  findings = paste(unlist(x[["source_finding_ids"]]), collapse = ";"), stringsAsFactors = FALSE)))
ints_df$ips_a <- vapply(ints_df$a, function(v) paste(map_ips(v), collapse = ";"), ""); ints_df$ips_b <- vapply(ints_df$b, function(v) paste(map_ips(v), collapse = ";"), "")
wtab(ints_df, "ch05_instrument_interactions.csv")

# US fiscal measures by instrument archetype (tracker, in-scope technologies). Each measure separately.
led <- rdgz("ledger_cells.csv.gz")
led_in <- led[led$scope == "in", ]
fis_spec <- list(obligated = 2022:2025, outlaid = 2022:2025, tax_expenditure_revenue_loss = 2025, loan_face_value = 2009:2026, loan_subsidy_cost = 2009:2026)
fis <- do.call(rbind, lapply(names(fis_spec), function(m) {
  x <- led_in[led_in$ledger == m & led_in$fiscal_year %in% fis_spec[[m]], ]
  if (!nrow(x)) return(NULL)
  a <- stats::aggregate(amount ~ archetype, x, sum); a$ledger <- m
  a$period <- if (length(fis_spec[[m]]) == 1) paste0("FY", fis_spec[[m]]) else paste0("FY", min(fis_spec[[m]]), "-FY", max(fis_spec[[m]]))
  a
}))
names(fis)[names(fis) == "archetype"] <- "instrument_id"
fis$measure <- unname(HB_TOOLS_LEDGER_LABEL[fis$ledger])
wtab(fis[, c("instrument_id", "ledger", "measure", "period", "amount")], "ch05_instrument_us_fiscal.csv")

# Ch5 reference table: one row per instrument
cons_lab <- stats::setNames(cons$label, cons$constraint_id); cons_fam <- stats::setNames(cons$family_id, cons$constraint_id)
cfam_lab <- stats::setNames(cfam$label, cfam$family_id)
lab_list <- function(ids) paste(ifelse(ids %in% names(cons_lab), cons_lab[ids], ids), collapse = "; ")
inst$primary_constraint_labels <- vapply(split_semi(inst$primary_constraints), lab_list, "")
inst$secondary_constraint_labels <- vapply(split_semi(inst$secondary_constraints), lab_list, "")
cnt <- function(i, pr) sum(pinst$instrument_id == i & pinst$primacy == pr)
inst$n_us_programs_primary <- vapply(inst$instrument_id, cnt, 0L, pr = "primary")
inst$n_us_programs_secondary <- vapply(inst$instrument_id, cnt, 0L, pr = "secondary")
inst$n_intl_records <- vapply(inst$instrument_id, function(i) sum(intl$instrument_id == i), 0L)
inst$n_intl_countries <- vapply(inst$instrument_id, function(i) length(unique(intl$country[intl$instrument_id == i])), 0L)
inst$n_eb_findings <- vapply(inst$instrument_id, function(i) if (i %in% ev_cov$instrument_id) ev_cov$n_findings[ev_cov$instrument_id == i] else 0L, 0)
inst$n_eb_interactions <- vapply(inst$instrument_id, function(i) sum(grepl(paste0("(^|;)", i, "($|;)"), paste(ints_df$ips_a, ints_df$ips_b, sep = ";"))), 0L)
ch05_ref <- inst[, c("instrument_id", "name", "family", "family_source", "description", "primary_mechanism", "primary_constraint_labels",
                     "secondary_constraint_labels", "typical_maturity_fit", "typical_supply_chain_fit", "relevant_design_features",
                     "typical_failure_modes", "conditionality_relevant", "operational", "n_us_programs_primary", "n_us_programs_secondary",
                     "n_intl_records", "n_intl_countries", "n_eb_findings", "n_eb_interactions")]
wtab(ch05_ref, "ch05_instrument_reference.csv")

# Facts (Ch5)
F5 <- list()
F5$n_inst <- add_fact(5, sprintf("The NEIS IPS taxonomy (methodology 0.9.0) defines %d policy instrument archetypes, grouped here into %d Evidence Base instrument families.",
  nrow(inst), length(unique(inst$family_id[inst$family_id != "other"]))), nrow(inst), "instrument archetypes", "methodology 0.9.0", S_IPS,
  "config/industrial_policy/instruments.csv", "IPS taxonomy", "instruments.csv (all rows)", caveats = "Family grouping uses the Evidence Base instrument crosswalk; 4 archetypes without a crosswalk row carry a producer assignment.",
  exhibits = "FIG-T01", headline = FALSE, geography = "n/a (taxonomy)")
F5$n_cons <- add_fact(5, sprintf("The IPS taxonomy lists %d investment constraints in %d constraint families that instruments are intended to address.", nrow(cons), nrow(cfam)),
  nrow(cons), "constraints", "methodology 0.9.0", S_IPS, "config/industrial_policy/constraints.csv; constraint_families.csv", "IPS taxonomy", "constraints.csv",
  caveats = "Taxonomy judgement, not empirical evidence.", exhibits = "FIG-T02", geography = "n/a (taxonomy)")
F5$n_atlas <- add_fact(5, sprintf("The Institutional Atlas v0.2 classifies %d federal programs to IPS instruments (%d program-instrument links: %d primary, %d secondary).",
  length(unique(pinst$program_id)), nrow(pinst), sum(pinst$primacy == "primary"), sum(pinst$primacy == "secondary")), length(unique(pinst$program_id)), "programs",
  paste0("as of ", d_atlas), S_ATLAS, "data/institutional_atlas/crosswalks/program_instrument.csv", "Institutional Atlas v0.2", "program_instrument.csv",
  caveats = "Instrument choice is an analyst classification of each program's form (Atlas limitations column).", exhibits = "FIG-T01")
zero_inst <- inst$name[inst$n_us_programs_primary + inst$n_us_programs_secondary == 0]
F5$zero <- add_fact(5, sprintf("%d IPS instrument archetypes have no federal program classified to them in the Atlas: %s.", length(zero_inst), paste(zero_inst, collapse = "; ")),
  length(zero_inst), "instrument archetypes", paste0("as of ", d_atlas), S_ATLAS, "program_instrument.csv", "Institutional Atlas v0.2", "program_instrument.csv",
  caveats = "Absence from the Atlas program list is not proof that no federal measure of that type exists (the Atlas covers 151 programs).", exhibits = "FIG-T01")
F5$intl <- add_fact(5, sprintf("The IPS country record sets hold %d non-US policy records across %d countries/sets with an instrument archetype assigned.", nrow(intl), length(unique(intl$country))),
  nrow(intl), "policy records", "December 2026", S_IPSREC, "data/reference/industrial_policy/<iso3>/records.yml", "IPS record sets", "records.yml (non-US)",
  caveats = "Records are programmes or instruments, not a census; China's set is deliberately incomplete (IPS notes).", geography = "G20 members (excl. US)")
F5$eb <- add_fact(5, sprintf("The Evidence Base links %d findings from %d studies to at least one IPS instrument through its policy cases.", length(unique(cov$finding_id)), length(unique(cov$study_id))),
  length(unique(cov$finding_id)), "findings", "corpus as of 2026-12-14", S_EB, "data/evidence_base/studies/*.yml (policy_cases.instrument_ids; config/evidence_base/instrument_crosswalk.csv)", "Evidence Base", "",
  status = "repository_computed", caveats = "Counts records, not effects; a finding can map to several instruments. Do not read as effectiveness.", geography = "multi-country")
for (i in seq_len(nrow(inst))) {
  n1 <- inst$n_us_programs_primary[i]; n2 <- inst$n_us_programs_secondary[i]
  if (n1 + n2 == 0) next
  ex <- utils::head(pinst$program_name[pinst$instrument_id == inst$instrument_id[i] & pinst$primacy == "primary"], 3)
  add_fact(5, sprintf("%d Atlas federal programs use %s as their primary instrument and %d as a secondary instrument%s.", n1, tolower(inst$name[i]), n2,
                      if (length(ex)) paste0(" (e.g. ", paste(ex, collapse = "; "), ")") else ""),
           n1, "programs (primary)", paste0("as of ", d_atlas), S_ATLAS, "crosswalks/program_instrument.csv", "Institutional Atlas v0.2",
           paste0("instrument_id=", inst$instrument_id[i]), caveats = "Analyst classification of program form.", exhibits = "FIG-T01")
}
for (k in which(fis$ledger == "obligated" & fis$amount > 5e8)) {
  add_fact(5, sprintf("Tracked federal obligations classified to %s totalled %s in FY2022-FY2025 for the in-scope technologies.", fis$instrument_id[k], hb_tools_bn(fis$amount[k])),
           round(fis$amount[k]), "USD (nominal), obligations", "FY2022-FY2025", S_USA_ACCT, "USAspending File B obligations_incurred, period 12", "NEIS federal spending tracker ledger_cells.csv.gz",
           paste0("ledger=obligated; archetype=", fis$instrument_id[k]), caveats = "Archetype and technology splits come from program_map shares, often assumptions; obligations only, not outlays or tax expenditures.",
           exhibits = "FIG-T04")
}

# FIG-T01: taxonomy with Atlas program counts by instrument
t01 <- rbind(data.frame(instrument_id = inst$instrument_id, primacy = "Primary instrument", n = inst$n_us_programs_primary),
             data.frame(instrument_id = inst$instrument_id, primacy = "Secondary instrument", n = inst$n_us_programs_secondary))
t01$name <- inst$name[match(t01$instrument_id, inst$instrument_id)]; t01$family <- inst$family[match(t01$instrument_id, inst$instrument_id)]
fam_order <- c(efam$label[order(efam$order)], "Other / administration")
inst$fam_rank <- match(inst$family, fam_order)
lev <- inst$name[order(-inst$fam_rank, inst$n_us_programs_primary + inst$n_us_programs_secondary)]
t01$name_f <- factor(t01$name, levels = lev)
fam_short <- function(x) sub(" \\(packages and comparators\\)", "", x)
t01$family_f <- factor(hb_wrap(fam_short(t01$family), 22), levels = unique(hb_wrap(fam_short(fam_order), 22)))
p <- ggplot(t01, aes(x = n, y = name_f, fill = primacy)) + geom_col(width = 0.7) +
  facet_grid(family_f ~ ., scales = "free_y", space = "free_y", switch = "y") +
  scale_fill_manual(values = c(`Primary instrument` = HB_NEIS[["dark_blue"]], `Secondary instrument` = HB_NEIS[["light_blue"]])) +
  scale_x_continuous(expand = expansion(mult = c(0, 0.05))) + labs(x = "Atlas federal programs (count)", y = NULL) +
  hb_theme(base = 8, grid = "x") + theme(strip.placement = "outside", strip.text.y.left = element_text(angle = 0, hjust = 1, size = 6.5, face = "plain", colour = HB_INK[["muted"]]),
                                         panel.spacing.y = unit(2, "pt"), axis.text.y = element_text(size = 6.6))
R$save(hb_figure("FIG-T01", p, t01[, c("family", "instrument_id", "name", "primacy", "n")],
  title = "The IPS instrument taxonomy and how many Atlas federal programs use each instrument",
  subtitle = "32 IPS instrument archetypes grouped by Evidence Base instrument family; bars count Atlas v0.2 programs classified to each",
  question = "Which instrument archetypes make up the NEIS taxonomy, and how many recorded federal programs use each as a primary or secondary instrument?",
  units = "Count of programs", period = paste0("Atlas v0.2 as of ", d_atlas), denominator = "151 Atlas federal programs (one program can use several instruments)",
  source_note = paste0("NEIS IPS taxonomy 0.9.0 (config/industrial_policy/instruments.csv, ", d_ips, "); NEIS Institutional Atlas v0.2 program-instrument crosswalk (data/institutional_atlas/crosswalks/program_instrument.csv, ", d_atlas, "); families from the Evidence Base instrument crosswalk. Program records cite statutes and agency documents (Atlas source register)."),
  caveats = c("Instrument assignment is an analyst classification of each program's financial form (ai_extracted in the crosswalk).", "Zero means no Atlas program is classified to the instrument, not that no federal measure of that type exists.",
              "Families for circularity, interconnection rules, public data and strategy archetypes are producer assignments (no Evidence Base crosswalk row)."),
  verification_status = "repository_computed", explanation = "Bars show how many of the Atlas's federal programs use each instrument archetype, split into primary and secondary use; the grouping shows the instrument families.",
  interpretation_risks = c("Counts of programs are not a measure of money, reach or effectiveness.", "The Atlas program list is selective (151 programs relevant to the electro-industrial supply chain)."),
  chapter = "5", body_h = 6.6, fact_ids = c(F5$n_inst, F5$n_atlas, F5$zero), src_ids = c(S_IPS, S_ATLAS), script = SCRIPT), "tools")

# FIG-T02: intended mechanism (primary/secondary constraints, aggregated to constraint families)
t02 <- do.call(rbind, lapply(seq_len(nrow(inst)), function(i) {
  pr <- split_semi(inst$primary_constraints[i])[[1]]; se <- split_semi(inst$secondary_constraints[i])[[1]]
  pr <- pr[nzchar(pr)]; se <- se[nzchar(se)]
  rows <- rbind(if (length(pr)) data.frame(constraint_id = pr, role = "Primary target") , if (length(se)) data.frame(constraint_id = se, role = "Secondary target"))
  if (is.null(rows)) return(NULL)
  rows$instrument_id <- inst$instrument_id[i]; rows
}))
t02$family_id <- unname(cons_fam[t02$constraint_id]); t02$constraint <- unname(cons_lab[t02$constraint_id])
t02$constraint_family <- unname(cfam_lab[t02$family_id])
t02f <- stats::aggregate(constraint_id ~ instrument_id + family_id + constraint_family, t02, function(x) length(unique(x)))
names(t02f)[4] <- "n_constraints"
t02f$role <- vapply(seq_len(nrow(t02f)), function(k) if (any(t02$instrument_id == t02f$instrument_id[k] & t02$family_id == t02f$family_id[k] & t02$role == "Primary target")) "Primary target" else "Secondary target only", "")
t02f$name <- inst$name[match(t02f$instrument_id, inst$instrument_id)]
t02f$name_f <- factor(t02f$name, levels = lev)
t02f$fam_f <- factor(hb_wrap(t02f$constraint_family, 14), levels = hb_wrap(cfam$label[order(cfam$order)], 14))
p <- ggplot(t02f, aes(x = fam_f, y = name_f, fill = role)) + geom_tile(colour = "white", linewidth = 0.6) +
  geom_text(aes(label = n_constraints), size = hb_pt(6.5), colour = ifelse(t02f$role == "Primary target", "white", HB_INK[["primary"]])) +
  scale_fill_manual(values = c(`Primary target` = HB_NEIS[["dark_blue"]], `Secondary target only` = HB_NEIS[["pale_blue"]])) +
  scale_x_discrete(position = "top", drop = FALSE) + scale_y_discrete(drop = FALSE) + labs(x = NULL, y = NULL) +
  hb_theme(base = 8) + theme(axis.text.x.top = element_text(size = 6.4, vjust = 0), axis.text.y = element_text(size = 6.6))
R$save(hb_figure("FIG-T02", p, t02[, c("instrument_id", "constraint_id", "constraint", "family_id", "constraint_family", "role")],
  title = "The investment constraints each instrument is designed to address, according to the NEIS taxonomy",
  subtitle = "Constraint families named as an instrument's primary or secondary target in the IPS taxonomy; numbers = constraints in the family",
  question = "Which investment barriers is each instrument intended to address under the NEIS IPS taxonomy?",
  units = "Count of named constraints per family", period = "IPS methodology 0.9.0", denominator = "26 constraints in 9 families",
  source_note = paste0("NEIS IPS taxonomy 0.9.0: config/industrial_policy/instruments.csv (primary_constraints, secondary_constraints), constraints.csv, constraint_families.csv (", d_ips, "). Rationales in fit_instrument_constraint.csv cite the earlier NEIS Handbook draft sections."),
  caveats = c("This is a NEIS taxonomy judgement of intended mechanism, not empirical evidence that the instrument relieves the constraint.", "Fit ratings in fit_instrument_constraint.csv (review_status draft) are not shown and are not effectiveness ratings."),
  verification_status = "repository_computed", explanation = "Each row is an instrument; dark cells mark constraint families containing a constraint the taxonomy names as the instrument's primary target, light cells secondary targets only.",
  interpretation_risks = c("Reads as intended design logic only; Ch6 covers what the evidence shows.", "Constraint families overlap (e.g. capital cost and demand risk interact)."),
  chapter = "5", body_h = 6.6, fact_ids = c(F5$n_cons), src_ids = c(S_IPS), script = SCRIPT), "tools")

# Instrument profiles
fit_r <- fit[fit$fit >= 2, ]
intl_ex <- function(i) { d <- intl[intl$instrument_id == i, ]; if (!nrow(d)) return(d); d <- d[!duplicated(d$country), ]; utils::head(d, 8) }
for (i in seq_len(nrow(inst))) {
  id <- inst$instrument_id[i]; nm <- inst$name[i]
  up <- ch05_us[ch05_us$instrument_id == id, ]
  f_i <- fis[fis$instrument_id == id, ]
  fr <- fit_r[fit_r$instrument_id == id, ]
  fr$constraint <- unname(cons_lab[fr$constraint_id]); fr$intended <- ifelse(fr$fit >= 3, "core intended target", "partial intended target")
  ev <- ev_cov[ev_cov$instrument_id == id, ]
  pp <- ch05_ptr[ch05_ptr$instrument_id == id, ]
  ii <- ints_df[grepl(paste0("(^|;)", id, "($|;)"), ints_df$ips_a) | grepl(paste0("(^|;)", id, "($|;)"), ints_df$ips_b), ]
  ie <- intl_ex(id)
  md <- c(paste0("# ", nm, " (`", id, "`)"),
    paste0("_Instrument profile · Snapshot ", SNAP, " · producer tools · family: ", inst$family[i], " · IPS taxonomy 0.9.0 (SRC-3009)_"), "",
    "## Definition", inst$description[i], "",
    "## Economic mechanism", paste0("Primary mechanism code in the IPS taxonomy: `", inst$primary_mechanism[i], "`. ", inst$description[i]), "",
    "## Design variants", paste0("Design features the taxonomy flags as relevant: ", ifelse(nzchar(inst$relevant_design_features[i] %||% ""), inst$relevant_design_features[i], "none listed"), "."),
    if (nrow(up)) paste0("Financial forms recorded for US programs (Atlas): ", paste(sort(unique(up$financial_form[nzchar(up$financial_form)])), collapse = ", "), ".") else NULL,
    paste0("Typical maturity fit: ", inst$typical_maturity_fit[i] %||% "", "; typical supply-chain stages: ", ifelse(nzchar(inst$typical_supply_chain_fit[i] %||% ""), inst$typical_supply_chain_fit[i], "not stage-specific"), "."), "",
    "## Investment barriers the instrument is intended to address (NEIS taxonomy judgement)",
    "_These are the constraints the IPS taxonomy says the instrument is designed to relieve. They are design logic, not evidence of effect, and the draft fit ratings are not effectiveness ratings._", "",
    paste0("- Primary target constraints: ", ifelse(nzchar(inst$primary_constraint_labels[i]), inst$primary_constraint_labels[i], "none listed")),
    paste0("- Secondary target constraints: ", ifelse(nzchar(inst$secondary_constraint_labels[i]), inst$secondary_constraint_labels[i], "none listed")),
    if (nrow(fr)) c("", hb_tools_md_table(fr, c("constraint", "intended", "rationale", "source"), c("Constraint", "Taxonomy reading", "Rationale (taxonomy)", "Taxonomy source"))) else NULL, "",
    "## US applications (Institutional Atlas v0.2)",
    if (nrow(up)) hb_tools_md_table(transform(up, eligibility = hb_tools_trunc(eligibility, 160)), c("program_id", "program_name", "primacy", "financial_form", "status", "administering", "eligibility"),
                                    c("Program", "Name", "Primacy", "Form", "Status (Atlas)", "Administering / financing institutions", "Eligibility (Atlas, truncated)"))
    else "No Atlas federal program is classified to this instrument (absence from the Atlas is not proof that no federal measure exists).", "",
    "## International applications (IPS country record sets; names only)",
    if (nrow(ie)) hb_tools_md_table(ie, c("country", "policy_id", "policy_name", "status"), c("Country/set", "Record", "Policy (record name)", "Record status field"))
    else "No non-US IPS record carries this archetype.",
    paste0("All ", inst$n_intl_records[i], " non-US records with this archetype are listed in `tables/ch05_instrument_international_records.csv`. Source: SRC-3010."), "",
    "## Documented empirical effects (pointers; synthesis in Chapter 6)",
    if (nrow(ev)) paste0("Evidence Base coverage: ", ev$n_findings, " findings from ", ev$n_studies, " studies map to this instrument (", ev$n_us_findings, " on US cases). By evidence type: ",
                         paste(paste0(HB_EVIDENCE_TYPES, " ", unlist(ev[1, HB_EVIDENCE_TYPES])), collapse = ", "), ". These are record counts, not a tally of positive or negative effects.")
    else "The Evidence Base holds no finding mapped to this instrument (evidence gap at the snapshot).",
    if (nrow(pp)) c("", hb_tools_md_table(transform(pp, principal_result = hb_tools_trunc(principal_result, 260)), c("evid_id", "finding_id", "country", "evidence_type", "principal_result", "source_location", "status_hb"),
                                          c("EVID", "EB finding", "Country", "Evidence type", "Reported finding", "Location in source", "Status"))) else NULL, "",
    "## Fiscal costs where measured (US, federal spending tracker; each measure separately, never summed)",
    if (nrow(f_i)) hb_tools_md_table(transform(f_i, amount = hb_tools_bn(amount)), c("measure", "period", "amount"), c("Measure", "Period", "Amount (nominal)"))
    else "The tracker records no amount under this archetype (it covers spending accounts, tax expenditures and loans; regulatory and trade instruments have no budget line).",
    if (nrow(f_i)) "Archetype and technology attribution follow tracker program_map shares, often assumptions (SRC-3000/3001/3002). In-scope technologies only." else NULL, "",
    "## Administrative requirements",
    if (nrow(up) && any(nzchar(up$administering))) paste0("US programs using this instrument are administered or financed by: ", paste(utils::head(unique(unlist(strsplit(up$administering[nzchar(up$administering)], "; "))), 12), collapse = "; "),
                                                          " (Atlas institution-program roles). Eligibility rules are recorded per program in `tables/ch05_instrument_us_programs.csv`.")
    else "No Atlas institution role recorded for this instrument.",
    paste0("Conditionality relevant (taxonomy flag): ", inst$conditionality_relevant[i], ". Operational instrument (taxonomy flag): ", inst$operational[i], "."), "",
    "## Known policy interactions (Evidence Base curated interactions)",
    if (nrow(ii)) hb_tools_md_table(ii, c("interaction_id", "a", "b", "type", "basis", "outcome"), c("Interaction", "Intervention A", "Intervention B", "Type", "Evidence basis", "Outcome affected"))
    else "No curated interaction record involves this instrument.", "",
    "## Evidence limitations",
    paste0("Typical failure modes named by the taxonomy (design risks, not measured outcomes): ", inst$typical_failure_modes[i] %||% "", ""),
    "Evidence Base records are AI-extracted (`source_checked` means an AI second pass, not researcher verification). Counts of findings depend on what the corpus has extracted so far and are not effect sizes.", "")
  writeLines(enc2utf8(md), file.path(P$profiles, "instruments", paste0(id, ".md")), useBytes = TRUE)
}

# ==================================================================================================================
# CHAPTER 7. The evolution of US industrial policy
# ==================================================================================================================
message("Chapter 7: expenditure series and policy landscape")
yr_spec <- list(appropriated = 2018:2025, obligated = 2018:2025, outlaid = 2018:2025, tax_expenditure_revenue_loss = 2018:2025,
                tax_expenditure_outlays = 2023:2025, loan_face_value = 2009:2026, loan_subsidy_cost = 2009:2026)
ann <- do.call(rbind, lapply(names(yr_spec), function(m) {
  x <- led[led$ledger == m & led$fiscal_year %in% yr_spec[[m]], ]
  a <- stats::aggregate(amount ~ fiscal_year + scope, x, sum); a$ledger <- m; a
}))
ann$measure <- unname(HB_TOOLS_LEDGER_LABEL[ann$ledger])
ann$note <- ifelse(ann$ledger == "loan_face_value", "Credit volume by commitment year (latest non-zero transaction); not spending; FY2025-26 include conditional commitments",
             ifelse(grepl("^tax_", ann$ledger), "First-year (nearest-to-actual) estimate of each OTA edition", ifelse(ann$ledger == "appropriated" & ann$fiscal_year == 2022, "Includes IIJA advance appropriations booked in FY2022", "")))
ann <- ann[order(ann$ledger, ann$scope, ann$fiscal_year), ]
wtab(ann[, c("ledger", "measure", "scope", "fiscal_year", "amount", "note")], "ch07_annual_by_ledger.csv")
proj <- led[led$ledger %in% c("tax_expenditure_revenue_loss", "tax_expenditure_outlays") & led$fiscal_year >= 2026 & led$scope == "in", ]
proj <- stats::aggregate(amount ~ ledger + fiscal_year, proj, sum)
wtab(proj, "ch07_tax_expenditure_projections_fy2027_edition.csv")

ann_in <- ann[ann$scope == "in", ]
F7 <- list()
get_amt <- function(m, y, sc = "in") { v <- ann$amount[ann$ledger == m & ann$fiscal_year == y & ann$scope == sc]; if (length(v)) v else NA }
for (m in c("obligated", "outlaid", "appropriated", "tax_expenditure_revenue_loss")) {
  for (y in c(2018, 2021, 2023, 2024, 2025)) {
    v <- get_amt(m, y); if (is.na(v)) next
    src <- if (grepl("^tax_", m)) S_OTA else S_USA_ACCT
    F7[[paste(m, y)]] <- add_fact(7, sprintf("%s for the tracker's in-scope electro-industrial and fossil technologies were %s in FY%d.", HB_TOOLS_LEDGER_SHORT[[m]], hb_tools_bn(v), y),
      round(v), paste0("USD (nominal), ", HB_TOOLS_LEDGER_SHORT[[m]]), paste0("FY", y), src,
      if (grepl("^tax_", m)) "Treasury OTA Tax Expenditures, Table 1, first-year estimate of the edition" else "USAspending File A/B, period 12",
      "NEIS federal spending tracker ledger_cells.csv.gz", paste0("ledger=", m, "; scope=in; fiscal_year=", y),
      caveats = paste("In scope = the 11 technologies plus a few buildings/industrial/hydropower lines; agencies outside the pull (NSF, NASA, DHS, USACE, TVA, DFC) are excluded.",
                      if (m == "appropriated" && y == 2022) "FY2022 includes IIJA advance appropriations." else "", "Never add to other measures."),
      exhibits = "FIG-T03", headline = (m == "obligated" && y == 2025))
  }
}
o22 <- sum(ann_in$amount[ann_in$ledger == "obligated" & ann_in$fiscal_year %in% 2018:2021]) / 4
o25 <- sum(ann_in$amount[ann_in$ledger == "obligated" & ann_in$fiscal_year %in% 2023:2025]) / 3
F7$oblratio <- add_fact(7, sprintf("Average annual in-scope obligations rose from %s in FY2018-FY2021 to %s in FY2023-FY2025.", hb_tools_bn(o22), hb_tools_bn(o25)),
  round(o25), "USD (nominal) per year, obligations", "FY2018-FY2021 vs FY2023-FY2025", S_USA_ACCT, "USAspending File B, period 12", "NEIS federal spending tracker ledger_cells.csv.gz",
  "ledger=obligated; scope=in", caveats = "Nominal dollars; FY2022 excluded from both averages as the transition year.", exhibits = "FIG-T03", headline = TRUE)
for (y in c(2021, 2024, 2025, 2026)) {
  v <- get_amt("loan_face_value", y); s <- get_amt("loan_subsidy_cost", y); if (is.na(v)) next
  add_fact(7, sprintf("Federal loans and loan guarantees committed in FY%d for in-scope technologies had a face value of %s and an original subsidy cost of %s (two separate measures).", y, hb_tools_bn(v), hb_tools_bn(s)),
    round(v), "USD (nominal), loan face value", paste0("FY", y, if (y == 2026) " (partial year to the 2026-11-28 pull)" else ""), S_USA_AWD, "USAspending award transactions (latest non-zero face value)",
    "NEIS federal spending tracker ledger_cells.csv.gz", paste0("ledger=loan_face_value/loan_subsidy_cost; fiscal_year=", y),
    caveats = "Face value is credit volume, not spending; includes conditional commitments in FY2025-26; Ex-Im Project Vault may be double-recorded (tracker flag).", exhibits = "FIG-T03")
}
F7$doe_port <- add_fact(7, "DOE's loan portfolio in USAspending award data totals USD 157.5bn of face value and USD 6.0bn of subsidy cost for FY2010-2026 after removing restated modifications; summing award summaries would give USD 241bn.",
  157.5e9, "USD (nominal), loan face value", "FY2010-FY2026", S_USA_AWD, "docs/federal-spending-tracker-methodology.md section 2b", "NEIS federal spending tracker (method note)", "assistance listing 81.126",
  caveats = "Restatement trap: USAspending repeats full face value on each modification.", exhibits = "")
te_first <- c(get_amt("tax_expenditure_revenue_loss", 2021), get_amt("tax_expenditure_revenue_loss", 2023))
F7$te_jump <- add_fact(7, sprintf("The first-year Treasury estimate of in-scope energy tax expenditures (revenue loss) went from %s for FY2021 to %s for FY2023, the first full year after the IRA.", hb_tools_bn(te_first[1]), hb_tools_bn(te_first[2])),
  round(te_first[2]), "USD (nominal), tax expenditure revenue loss", "FY2021 vs FY2023", S_OTA, "OTA FY2023 and FY2025 editions, Table 1 first-year estimates", "NEIS federal spending tracker ledger_cells.csv.gz",
  "ledger=tax_expenditure_revenue_loss", caveats = "Estimates, not outlays; each comes from a different edition; technology splits assumed.", exhibits = "FIG-T03", headline = TRUE)

# Legislation (FY2022-FY2025, in scope), each ledger separately
leg <- stats::aggregate(amount ~ legislation + ledger, led_in[led_in$fiscal_year %in% 2022:2025, ], sum)
leg$measure <- unname(HB_TOOLS_LEDGER_LABEL[leg$ledger]); leg$period <- "FY2022-FY2025"
wtab(leg[order(leg$ledger, leg$legislation), c("legislation", "ledger", "measure", "period", "amount")], "ch07_by_legislation.csv")
for (lg in c("IIJA", "IRA")) for (m in c("appropriated", "obligated", "outlaid")) {
  v <- leg$amount[leg$legislation == lg & leg$ledger == m]; if (!length(v)) next
  add_fact(7, sprintf("%s-funded %s for in-scope technologies totalled %s over FY2022-FY2025.", lg, tolower(HB_TOOLS_LEDGER_SHORT[[m]]), hb_tools_bn(v)),
    round(v), paste0("USD (nominal), ", HB_TOOLS_LEDGER_SHORT[[m]]), "FY2022-FY2025", if (lg == "IIJA") S_IIJA else S_IRA, "USAspending File A/B; IIJA = DEFC Z/1; IRA = labelled program activities and new FY2022 accounts",
    "NEIS federal spending tracker ledger_cells.csv.gz", paste0("legislation=", lg, "; ledger=", m),
    caveats = "Legislation is assigned by tracker rules (legislation_rules.csv); IRA tax credits are in the tax-expenditure ledger (legislation 'Tax code'), not here.", exhibits = "FIG-T03")
}
invisible(add_fact(7, "CHIPS for America Fund spending (semiconductors) is outside the tracker's 11-technology scope; the CHIPS Manufacturing Incentives program records USD 31.1bn of obligations and USD 15.6bn of outlays in FY2022-FY2025 at program level.",
  31086820451, "USD (nominal), obligations", "FY2022-FY2025", S_USA_ACCT, "outputs/institutional_atlas/tables/program_fiscal_attribution.csv (US-CHIPS-MFG-INCENTIVES)", "Institutional Atlas v0.2 program fiscal attribution (tracker lines)", "US-CHIPS-MFG-INCENTIVES",
  caveats = "Account 013-0520 line totals; scope 'adjacent/out' in the tracker.", exhibits = "FIG-I10"))
F7$gao <- add_fact(7, "The tracker's DOE IIJA obligations through FY2025 (USD 30.6bn) and IRA obligations (USD 21.7bn) are within 5% of GAO's figures (USD 30.2bn and USD 20.8bn).",
  30.6e9, "USD (nominal), obligations", "through 2025-09-30", S_GAO, "GAO-26-109087 funding tables; tracker methodology section 3", "NEIS federal spending tracker validation", "DOE only",
  status = "repository_computed", caveats = "DOE only; IIJA budget authority differs more (tracker 47.0bn File A vs GAO 56.0bn).")

# Statutory amounts by law (authorizations vs appropriations vs scores; never summed across bases)
stat <- rdgz("statutory_cells.csv.gz")
stat$in_scope <- stat$tech %in% HB_TECH_ORDER
st <- stats::aggregate(amount ~ legislation + amount_basis + in_scope, stat, sum)
wtab(st[order(st$legislation, st$amount_basis), ], "ch07_statutory_amounts_by_law.csv")
for (k in which(st$in_scope)) add_fact(7, sprintf("%s provisions mapped to the 11 technologies carry %s of %s amounts in the RMI 2022 provisions table.", st$legislation[k], hb_tools_bn(st$amount[k]), gsub("_", " ", st$amount_basis[k])),
  round(st$amount[k]), paste0("USD (nominal), ", st$amount_basis[k]), "at enactment (2021-2022)", S_RMI, "config/federal_spending/legislation_provisions.csv", "NEIS federal spending tracker statutory_cells.csv.gz",
  paste0("legislation=", st$legislation[k], "; amount_basis=", st$amount_basis[k]), caveats = "Amounts at enactment; predates P.L. 119-21 rescissions and credit changes; tax-credit 'score' amounts are JCT ex ante estimates.")

# FIG-T03: annual series, one panel per measure (never added)
t03 <- ann_in[ann_in$ledger %in% c("appropriated", "obligated", "outlaid", "tax_expenditure_revenue_loss", "loan_face_value", "loan_subsidy_cost") & ann_in$fiscal_year >= 2018, ]
t03$panel <- factor(hb_wrap(HB_TOOLS_LEDGER_LABEL[t03$ledger], 34), levels = hb_wrap(HB_TOOLS_LEDGER_LABEL[c("appropriated", "obligated", "outlaid", "tax_expenditure_revenue_loss", "loan_face_value", "loan_subsidy_cost")], 34))
t03$lab <- sprintf("%.1f", t03$amount / 1e9)
p <- ggplot(t03, aes(x = factor(fiscal_year), y = amount / 1e9)) + geom_col(fill = HB_NEIS[["blue"]], width = 0.7) +
  geom_text(aes(label = lab), vjust = -0.3, size = hb_pt(5.6), colour = HB_INK[["secondary"]]) +
  facet_wrap(~panel, ncol = 2, scales = "free_y") + scale_y_continuous(expand = expansion(mult = c(0, 0.18))) +
  labs(x = "Federal fiscal year", y = "USD billion (nominal)") + hb_theme(base = 8, grid = "y") + theme(axis.text.x = element_text(size = 6.2))
R$save(hb_figure("FIG-T03", p, t03[, c("ledger", "measure", "fiscal_year", "amount", "note")],
  title = "Federal support for electro-industrial and fossil technologies, by fiscal measure, FY2018-FY2026",
  subtitle = "Six separate measures, each on its own scale; in-scope technologies of the NEIS federal spending tracker; never add panels together",
  question = "How has federal industrial-policy support for the tracked technologies changed each year since FY2018, measured separately as budget authority, obligations, outlays, tax expenditures and loans?",
  units = "USD billion, nominal", period = "FY2018-FY2025 (loans to FY2026, partial)", denominator = "In-scope technology cells (11 technologies plus minor buildings, industrial and hydropower lines)",
  source_note = paste0("USAspending.gov File A/B account data and award transactions (pulled 2026-11-28); Treasury OTA Tax Expenditures FY2020-FY2027 editions, Table 1. NEIS federal spending tracker ledger_cells.csv.gz (built ", d_tracker, ", 96a00f15); method docs/federal-spending-tracker-methodology.md."),
  caveats = c("FY2022 budget authority includes IIJA advance appropriations booked in that year.", "Tax expenditures are first-year estimates from each OTA edition (estimates, not outlays).",
              "Loan face value is credit volume by commitment year, not spending; FY2025-26 include conditional commitments; FY2026 is a partial year.", "Agencies outside the pull (NSF, NASA, DHS, USACE, TVA, DFC) are excluded; technology attribution uses program_map shares that are often assumptions."),
  verification_status = "repository_computed", explanation = "Each panel is one fiscal measure; obligations rose from about USD 5-8bn a year in FY2018-FY2022 to USD 38-46bn in FY2024-FY2025 as IIJA and IRA money was committed, tax expenditure estimates stepped up with the IRA credits, and loan commitments jumped in FY2025.",
  interpretation_risks = c("Panels use different scales and different concepts; do not compare heights across panels or add them.", "Loan subsidy cost can be negative in a year because of re-estimates and cancellations."),
  chapter = "7", body_h = 5.6, fact_ids = unlist(F7[c("obligated 2025", "obligated 2018", "oblratio", "te_jump")]), src_ids = c(S_USA_ACCT, S_USA_AWD, S_OTA), script = SCRIPT), "tools")

# FIG-T04: by instrument family (obligations; tax-expenditure revenue loss), each measure its own panel
fam_of <- function(a) { f <- inst$family[match(a, inst$instrument_id)]; f[is.na(f)] <- "Other / administration"; f }
t04 <- led_in[led_in$ledger %in% c("obligated", "tax_expenditure_revenue_loss") & led_in$fiscal_year %in% 2018:2025, ]
t04$family <- fam_of(t04$archetype)
t04 <- stats::aggregate(amount ~ ledger + fiscal_year + family, t04, sum)
t04_arch <- stats::aggregate(amount ~ ledger + fiscal_year + archetype, led_in[led_in$fiscal_year %in% 2018:2026, ], sum)
wtab(t04_arch[order(t04_arch$ledger, t04_arch$archetype, t04_arch$fiscal_year), ], "ch07_by_instrument_archetype.csv")
t04$panel <- factor(HB_TOOLS_LEDGER_SHORT[t04$ledger], levels = HB_TOOLS_LEDGER_SHORT[c("obligated", "tax_expenditure_revenue_loss")])
t04$family_f <- factor(t04$family, levels = fam_order)
famcol <- stats::setNames(HB_TOOLS_FAMILY_COL[c(efam$family_id[order(efam$order)], "other")], fam_order)
p <- ggplot(t04, aes(x = factor(fiscal_year), y = amount / 1e9, fill = family_f)) + geom_col(width = 0.72) +
  facet_wrap(~panel, ncol = 2, scales = "free_y") + scale_fill_manual(values = famcol, drop = TRUE, labels = function(x) hb_wrap(x, 26)) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.05))) + labs(x = "Federal fiscal year", y = "USD billion (nominal)") +
  hb_theme(base = 8, grid = "y") + theme(axis.text.x = element_text(size = 6.2), legend.text = element_text(size = 6.4)) + guides(fill = guide_legend(nrow = 3))
fam_fy25 <- t04[t04$ledger == "obligated" & t04$fiscal_year == 2025, ]; fam_fy25 <- fam_fy25[order(-fam_fy25$amount), ]
F7$fam25 <- add_fact(7, sprintf("In FY2025 the largest instrument family by tracked in-scope obligations was %s (%s), followed by %s (%s).", fam_fy25$family[1], hb_tools_bn(fam_fy25$amount[1]), fam_fy25$family[2], hb_tools_bn(fam_fy25$amount[2])),
  round(fam_fy25$amount[1]), "USD (nominal), obligations", "FY2025", S_USA_ACCT, "USAspending File B", "NEIS federal spending tracker ledger_cells.csv.gz (archetype -> family)", "ledger=obligated; fiscal_year=2025",
  caveats = "Archetype per account line follows program_map; families from the Evidence Base crosswalk.", exhibits = "FIG-T04")
te25 <- t04[t04$ledger == "tax_expenditure_revenue_loss" & t04$fiscal_year == 2025, ]; te25 <- te25[order(-te25$amount), ]
F7$te25 <- add_fact(7, sprintf("Of the FY2025 first-year in-scope tax-expenditure estimate, %s is classified to %s and %s to %s.", hb_tools_bn(te25$amount[1]), te25$family[1], hb_tools_bn(te25$amount[2]), te25$family[2]),
  round(te25$amount[1]), "USD (nominal), tax expenditure revenue loss", "FY2025", S_OTA, "OTA FY2027 edition Table 1", "NEIS federal spending tracker ledger_cells.csv.gz", "ledger=tax_expenditure_revenue_loss; fiscal_year=2025",
  caveats = "Investment credits (48/48E, 30D, 48C) map to the capital-finance family, production credits (45/45Y, 45X, 45U, 45V) to production support.", exhibits = "FIG-T04")
R$save(hb_figure("FIG-T04", p, t04[, c("ledger", "fiscal_year", "family", "amount")],
  title = "Federal support by instrument family: obligations and tax expenditures, FY2018-FY2025",
  subtitle = "Two separate measures, each stacked by instrument family; in-scope technologies of the NEIS federal spending tracker",
  question = "Through which instrument families has federal support for the tracked technologies flowed each year, separately for spending obligations and tax expenditures?",
  units = "USD billion, nominal", period = "FY2018-FY2025", denominator = "In-scope technology cells",
  source_note = paste0("USAspending.gov File B (obligations, pulled 2026-11-28); Treasury OTA Tax Expenditures, Table 1 first-year estimates (FY2020-FY2027 editions). NEIS federal spending tracker ledger_cells.csv.gz (built ", d_tracker, "); instrument archetypes from config/federal_spending/program_map.csv and tax_expenditure_map.csv; families from config/evidence_base/instrument_crosswalk.csv."),
  caveats = c("Archetype per account line is a tracker mapping; mixed program activities (e.g. EERE 'Infrastructure Investment and Jobs Act') carry assumed splits.", "'Other / administration' includes program administration lines.", "Loan face value and subsidy cost appear in FIG-T03 only."),
  verification_status = "repository_computed", explanation = "Capital-finance archetypes (grants, loans) are the largest family in obligations in every year, followed by innovation; in tax expenditures investment-type credits remain largest while production support grows after the IRA production credits.",
  interpretation_risks = c("The two panels measure different things (cash commitments vs estimated revenue forgone) and must not be added.", "Family assignment is a classification choice."),
  chapter = "7", body_h = 4.2, fact_ids = c(F7$fam25, F7$te25), src_ids = c(S_USA_ACCT, S_OTA), script = SCRIPT), "tools")

# FIG-T05a/b/c: technology x stage heatmaps, one measure each
tech_stage_tile <- function(m, years, id, title, question, units, period, src_note, srcs, caveats, expl, ftext) {
  x <- led_in[led_in$ledger == m & led_in$fiscal_year %in% years & led_in$tech %in% HB_TECH_ORDER, ]
  a <- stats::aggregate(amount ~ tech + stage, x, sum)
  grid0 <- expand.grid(tech = HB_TECH_ORDER, stage = c(HB_STAGE_ORDER, "All"), stringsAsFactors = FALSE)
  g <- merge(grid0, a, all.x = TRUE)
  g$lab <- ifelse(is.na(g$amount), "–", ifelse(abs(g$amount) >= 1e9, sprintf("%.1f", g$amount / 1e9), ifelse(abs(g$amount) >= 1e8, sprintf("%.2f", g$amount / 1e9), "<0.1")))
  g$fillv <- ifelse(is.na(g$amount) | g$amount <= 0, NA, log10(pmax(g$amount, 1)))
  g$tech_f <- factor(g$tech, levels = rev(HB_TECH_ORDER))
  g$stage_f <- factor(ifelse(g$stage == "All", "Not stage-\nspecific", hb_wrap(HB_STAGE_LABEL[g$stage], 12)), levels = c(hb_wrap(HB_STAGE_LABEL[HB_STAGE_ORDER], 12), "Not stage-\nspecific"))
  p <- ggplot(g, aes(stage_f, tech_f, fill = fillv)) + geom_tile(colour = "white", linewidth = 0.7) +
    geom_text(aes(label = lab, colour = !is.na(fillv) & fillv > 9.5), size = hb_pt(6.6), show.legend = FALSE) +
    scale_colour_manual(values = c(`TRUE` = "white", `FALSE` = HB_INK[["primary"]])) +
    scale_fill_gradientn(colours = HB_SEQ, na.value = HB_MISSING_FILL, guide = "none") + scale_x_discrete(position = "top") + labs(x = NULL, y = NULL) +
    hb_theme(base = 8) + theme(axis.text.x.top = element_text(size = 6.6))
  R$save(hb_figure(id, p, g[, c("tech", "stage", "amount")], title = title,
    subtitle = paste0(HB_TOOLS_LEDGER_LABEL[[m]], ", ", period, "; USD billion; – = no amount mapped to the cell by the tracker"),
    question = question, units = units, period = period, denominator = "11 technologies x six stages (plus amounts the tracker could not assign to a stage)",
    source_note = src_note, caveats = caveats, verification_status = "repository_computed", explanation = expl,
    interpretation_risks = c("Cell attribution relies on program_map shares, many marked low confidence; small cells are sensitive to these assumptions.", "'–' means the tracker mapped nothing to the cell, not that the cell receives no federal support (e.g. via agencies outside the pull or regulation)."),
    chapter = "7", body_h = 4.0, fact_ids = ftext, src_ids = srcs, script = SCRIPT), "tools")
  a$ledger <- m; a$period <- period; a
}
ts_obl <- stats::aggregate(amount ~ tech + stage, led_in[led_in$ledger == "obligated" & led_in$fiscal_year %in% 2022:2025 & led_in$tech %in% HB_TECH_ORDER, ], sum)
ts_obl <- ts_obl[order(-ts_obl$amount), ]
F7$ts_top <- add_fact(7, sprintf("The largest technology-stage cells by in-scope obligations in FY2022-FY2025 were %s.", paste(sprintf("%s %s (%s)", ts_obl$tech[1:4], ts_obl$stage[1:4], hb_tools_bn(ts_obl$amount[1:4])), collapse = "; ")),
  round(ts_obl$amount[1]), "USD (nominal), obligations", "FY2022-FY2025", S_USA_ACCT, "USAspending File B", "NEIS federal spending tracker ledger_cells.csv.gz", "ledger=obligated; tech x stage",
  caveats = "Shares from program_map; 'All' = not stage-specific.", exhibits = "FIG-T05a")
src_led <- paste0("USAspending.gov File B account data and award transactions (pulled 2026-11-28); Treasury OTA Tax Expenditures (FY2027 edition Table 1 for FY2025). NEIS federal spending tracker ledger_cells.csv.gz (built ", d_tracker, ", 96a00f15); technology x stage attribution from config/federal_spending/program_map.csv, award_rules.csv and tax_expenditure_map.csv.")
t05 <- rbind(
  tech_stage_tile("obligated", 2022:2025, "FIG-T05a", "Federal obligations by technology and supply-chain stage, FY2022-FY2025",
    "Where along each technology's supply chain did tracked federal obligations go in FY2022-FY2025?", "USD billion, nominal (cumulative obligations)", "FY2022-FY2025",
    src_led, S_USA_ACCT, c("Obligations summed over four fiscal years (additive within this one measure).", "Account lines with several cells are split by assumed shares."),
    "Grid, solar and EV deployment cells hold the largest obligations, followed by battery deployment, oil extraction and nuclear (not stage-specific); many upstream cells are small or empty.", F7$ts_top),
  tech_stage_tile("tax_expenditure_revenue_loss", 2025, "FIG-T05b", "Tax expenditures (revenue loss) by technology and supply-chain stage, FY2025",
    "How is the FY2025 Treasury estimate of energy tax expenditures distributed across technologies and stages?", "USD billion, nominal (estimated revenue loss)", "FY2025",
    src_led, S_OTA, c("Single-year first estimate from the FY2027 OTA edition; projections are not shown.", "Technology splits of each credit line are tracker assumptions (tax_expenditure_map.csv)."),
    "Deployment credits dominate: solar, EVs, batteries (storage) and wind; 45X manufacturing amounts are spread across component and assembly cells; fossil extraction carries the legacy expensing and depletion provisions.", character()),
  tech_stage_tile("loan_face_value", 2009:2026, "FIG-T05c", "Federal loan and guarantee face value by technology and supply-chain stage, FY2009-FY2026",
    "Where along each technology's supply chain have federal loan and guarantee commitments been made?", "USD billion, nominal (loan face value, credit volume)", "FY2009-FY2026",
    src_led, S_USA_AWD, c("Face value is credit volume, not spending, and includes FY2025-26 conditional commitments.", "Covers DOE LPO/ATVM, USDA energy listings and Ex-Im awards in the pull; DFC and DoD OSC loans are not included.", "ANDP Holdco's 2026 conditional commitments (USD 17.5bn) are unclassified by technology and excluded."),
    "Loan face value is largest in grid, nuclear and solar deployment, followed by battery and EV assembly.", character()))
wtab(t05, "ch07_by_technology_stage.csv")

# FIG-T06: manufacturing vs deployment, per measure
t06 <- led_in[led_in$ledger %in% c("obligated", "tax_expenditure_revenue_loss", "loan_face_value") & led_in$fiscal_year %in% 2018:2025, ]
t06$stage_group <- hb_tools_stage_group(t06$stage)
t06 <- stats::aggregate(amount ~ ledger + fiscal_year + stage_group, t06, sum)
t06$panel <- factor(HB_TOOLS_LEDGER_SHORT[t06$ledger], levels = HB_TOOLS_LEDGER_SHORT[c("obligated", "tax_expenditure_revenue_loss", "loan_face_value")])
t06$sg <- factor(t06$stage_group, levels = HB_TOOLS_STAGE_GROUP_ORDER)
wtab(t06[order(t06$ledger, t06$fiscal_year, t06$sg), c("ledger", "fiscal_year", "stage_group", "amount")], "ch07_stage_group_by_year.csv")
sg_share <- function(m, yrs, g) { x <- t06[t06$ledger == m & t06$fiscal_year %in% yrs, ]; sum(x$amount[x$stage_group == g]) / sum(x$amount) }
F7$mfg <- list()
for (m in c("obligated", "tax_expenditure_revenue_loss", "loan_face_value")) for (per in list(2018:2021, 2023:2025)) {
  sm <- sg_share(m, per, "Manufacturing"); sd <- sg_share(m, per, "Deployment & use")
  F7$mfg[[length(F7$mfg) + 1]] <- add_fact(7, sprintf("In FY%d-FY%d, %.0f%% of %s for in-scope technologies was attributed to manufacturing stages (components, assembly) and %.0f%% to deployment.",
                    min(per), max(per), 100 * sm, tolower(HB_TOOLS_LEDGER_SHORT[[m]]), 100 * sd),
    round(100 * sm, 1), "percent of the measure's in-scope total", paste0("FY", min(per), "-FY", max(per)), if (m == "obligated") S_USA_ACCT else if (m == "loan_face_value") S_USA_AWD else S_OTA,
    "tracker stage attribution", "NEIS federal spending tracker ledger_cells.csv.gz", paste0("ledger=", m),
    caveats = "Shares within one measure only; the remainder is upstream materials, recovery or not stage-specific; stage splits are tracker assumptions.", exhibits = "FIG-T06", headline = (m == "tax_expenditure_revenue_loss" && max(per) == 2025))
}
p <- ggplot(t06, aes(x = factor(fiscal_year), y = amount / 1e9, fill = sg)) + geom_col(width = 0.72) + facet_wrap(~panel, ncol = 3, scales = "free_y") +
  scale_fill_manual(values = HB_TOOLS_STAGE_GROUP_COL) + scale_y_continuous(expand = expansion(mult = c(0, 0.05))) +
  labs(x = "Federal fiscal year", y = "USD billion (nominal)") + hb_theme(base = 8, grid = "y") + theme(axis.text.x = element_text(size = 5.6, angle = 90, vjust = 0.5))
R$save(hb_figure("FIG-T06", p, t06[, c("ledger", "fiscal_year", "stage_group", "amount")],
  title = "Manufacturing versus deployment support, by fiscal measure, FY2018-FY2025",
  subtitle = "Each panel is one measure stacked by supply-chain stage group; manufacturing = components and assembly",
  question = "How has the split of federal support between manufacturing, upstream materials and deployment changed, separately for obligations, tax expenditures and loan commitments?",
  units = "USD billion, nominal", period = "FY2018-FY2025", denominator = "In-scope technology cells per measure",
  source_note = paste0("USAspending.gov File B and award transactions (pulled 2026-11-28); Treasury OTA Tax Expenditures Table 1 first-year estimates. NEIS federal spending tracker ledger_cells.csv.gz (built ", d_tracker, "); stage attribution per program_map / tax_expenditure_map / award_rules."),
  caveats = c("Stage groups: upstream = extraction + refining; manufacturing = components + assembly; 'not stage-specific' = lines the tracker could not assign (much R&D).", "Loan face value is credit volume, not spending."),
  verification_status = "repository_computed", explanation = "Deployment is the largest stage group in every measure and year; manufacturing rises from 0% of tax expenditures before the IRA to 8% in FY2025 (45X) and from 0% of loan face value in FY2018-21 to 26% in FY2025.",
  interpretation_risks = c("Panels are separate measures on separate scales.", "Stage splits of tax credits are assumptions (e.g. 45X by component)."),
  chapter = "7", body_h = 3.8, fact_ids = unlist(F7$mfg), src_ids = c(S_USA_ACCT, S_OTA, S_USA_AWD), script = SCRIPT), "tools")

# FIG-T07: policy landscape snapshots (Atlas v0.2)
snap <- rd("outputs", "institutional_atlas", "tables", "v02_snapshots.csv")
snap$snapshot <- ifelse(snap$date == "2021-01-01", "1 Jan 2021", ifelse(snap$date == "2024-01-01", "1 Jan 2024", paste0("Latest (", format(as.Date(max(snap$date)), "%d %b %Y"), ")")))
snap_lev <- c("1 Jan 2021", "1 Jan 2024", unique(snap$snapshot[!snap$snapshot %in% c("1 Jan 2021", "1 Jan 2024")]))
status_group <- c(active = "Active", active_legacy_only = "Active for legacy projects only", funded_not_launched = "Funded, not launched", authorized_not_funded = "Authorized, not funded",
                  closed_to_new_awards = "Closed / exhausted / expired", funding_exhausted = "Closed / exhausted / expired", expired = "Closed / exhausted / expired", terminated = "Terminated",
                  not_yet_in_force = "Not yet in force", proposed = "Proposed", unknown = "Status unknown")
snap$status_group <- unname(status_group[snap$status]); snap$status_group[is.na(snap$status_group)] <- "Status unknown"
sg_lev <- c("Active", "Active for legacy projects only", "Funded, not launched", "Authorized, not funded", "Closed / exhausted / expired", "Terminated", "Proposed", "Not yet in force", "Status unknown")
t07 <- as.data.frame(table(snapshot = snap$snapshot, status_group = snap$status_group)); t07 <- t07[t07$Freq > 0, ]
t07$snapshot <- factor(t07$snapshot, levels = rev(snap_lev)); t07$status_group <- factor(t07$status_group, levels = sg_lev)
stcol <- c(Active = HB_NEIS[["dark_blue"]], `Active for legacy projects only` = HB_NEIS[["light_blue"]], `Funded, not launched` = HB_NEIS[["teal"]], `Authorized, not funded` = HB_NEIS[["pale_blue"]],
           `Closed / exhausted / expired` = HB_NEIS[["gold"]], Terminated = HB_NEIS[["rose"]], Proposed = HB_NEIS[["purple"]], `Not yet in force` = HB_INK[["hairline"]], `Status unknown` = HB_MISSING_FILL)
p <- ggplot(t07, aes(y = snapshot, x = Freq, fill = status_group)) + geom_col(width = 0.65, colour = "white", linewidth = 0.2) +
  geom_text(aes(label = ifelse(Freq >= 4, Freq, "")), position = position_stack(vjust = 0.5), size = hb_pt(6.4), colour = ifelse(t07$status_group %in% c("Active", "Terminated", "Proposed", "Funded, not launched"), "white", HB_INK[["primary"]])) +
  scale_fill_manual(values = stcol, labels = function(x) hb_wrap(x, 22)) + scale_x_continuous(expand = expansion(mult = c(0, 0.02))) +
  labs(x = "Atlas federal programs (count)", y = NULL) + hb_theme(base = 8, grid = "x") + guides(fill = guide_legend(nrow = 3))
chg <- as.data.frame(table(snapshot = snap$snapshot, change = snap$change)); chg <- chg[chg$Freq > 0, ]
wtab(reshape(chg, idvar = "snapshot", timevar = "change", direction = "wide"), "ch07_snapshot_change_counts.csv")
wtab(t07[order(t07$snapshot, t07$status_group), ], "ch07_snapshot_status_counts.csv")
snap_w <- snap[, c("program_id", "name", "date", "status", "change", "note", "source_id")]
snap_w$effective_date <- progs$effective_date[match(snap_w$program_id, progs$program_id)]
snap_w$valid_from <- progs$valid_from[match(snap_w$program_id, progs$program_id)]
snap_w$expiration_date <- progs$expiration_date[match(snap_w$program_id, progs$program_id)]
wtab(snap_w[order(snap_w$program_id, snap_w$date), ], "ch07_program_snapshots.csv")
nstat <- function(dt, st) sum(snap$date == dt & snap$status %in% st)
latest <- max(snap$date)
F7$snap <- add_fact(7, sprintf("Of the %d Atlas federal programs, %d were active on 1 January 2021, %d on 1 January 2024 and %d on %s (plus %d active for legacy projects only).",
    length(unique(snap$program_id)), nstat("2021-01-01", "active"), nstat("2024-01-01", "active"), nstat(latest, "active"), latest, nstat(latest, "active_legacy_only")),
  nstat(latest, "active"), "programs", paste0("2021-01-01, 2024-01-01, ", latest), S_ATLAS, "outputs/institutional_atlas/tables/v02_snapshots.csv", "Institutional Atlas v0.2 snapshots (R/institutional_atlas/ia_v02.R)", "all programs",
  caveats = sprintf("The Atlas program list was built in 2026 around the current landscape, so programs that ended before 2021 are under-represented; %d programs have unknown status at the latest snapshot.", nstat(latest, "unknown")),
  exhibits = "FIG-T07", headline = TRUE)
F7$nyif <- add_fact(7, sprintf("%d of the Atlas programs were not yet in force on 1 January 2021, and %d were still not in force on 1 January 2024.", nstat("2021-01-01", "not_yet_in_force"), nstat("2024-01-01", "not_yet_in_force")),
  nstat("2021-01-01", "not_yet_in_force"), "programs", "2021-01-01; 2024-01-01", S_ATLAS, "v02_snapshots.csv", "Institutional Atlas v0.2 snapshots", "status=not_yet_in_force", exhibits = "FIG-T07",
  caveats = "Includes IIJA (Nov 2021), CHIPS (Aug 2022), IRA (Aug 2022) programs and 2025-26 trade measures.")
for (cg in c("new", "expanded", "restricted", "discontinued")) {
  n <- sum(snap$date == latest & snap$change == cg)
  ex <- utils::head(snap$name[snap$date == latest & snap$change == cg], 4)
  add_fact(7, sprintf("Between 1 January 2024 and %s, the Atlas records %d programs as %s (e.g. %s).", latest, n, cg, paste(ex, collapse = "; ")),
    n, "programs", paste0("2024-01-01 to ", latest), S_ATLAS, "v02_snapshots.csv (change column)", "Institutional Atlas v0.2 snapshots", paste0("change=", cg),
    caveats = "Change categories are Atlas analyst classifications citing each program's source (see tables/ch07_program_snapshots.csv).", exhibits = "FIG-T07")
}
p07b <- chg; p07b$snapshot <- factor(p07b$snapshot, levels = rev(snap_lev))
R$save(hb_figure("FIG-T07", p, t07,
  title = "The US federal program landscape at three dates: 2021, 2024 and December 2026",
  subtitle = "Implementation status of the 151 Institutional Atlas v0.2 programs at each snapshot date",
  question = "How many of today's recorded federal industrial-policy programs were in force, funded, restricted or ended at the start of 2021, the start of 2024 and the latest Atlas date?",
  units = "Count of programs", period = paste0("Snapshots 2021-01-01, 2024-01-01, ", latest), denominator = "151 Atlas v0.2 programs (same set at every date)",
  source_note = paste0("NEIS Institutional Atlas v0.2 program snapshots (outputs/institutional_atlas/tables/v02_snapshots.csv, built by R/institutional_atlas/ia_v02.R, ", d_atlas, "); each snapshot cites a statute, proclamation, Federal Register notice or agency source (Atlas source register)."),
  caveats = c("The program set is today's list; programs that ended before 2021 and were never in the Atlas are absent, so the 2021 bar understates the 2021 landscape.", "'Status unknown' is shown in placeholder grey and is not 'inactive'.",
              "Change categories at the latest date (new, expanded, restricted, discontinued) are tabulated in tables/ch07_snapshot_change_counts.csv and listed by program in tables/ch07_program_snapshots.csv."),
  verification_status = "repository_computed", explanation = "Most of today's programs were not yet in force in 2021; IIJA, CHIPS and IRA programs were active by 2024; by late 2026 more programs are active only for legacy projects or terminated after the 2025 legislation and executive actions.",
  interpretation_risks = c("Counts treat a USD 250bn loan authority and a small grant equally.", "Atlas status at the latest date is partly ai_extracted."),
  chapter = "7", body_h = 2.6, fact_ids = c(F7$snap, F7$nyif), src_ids = c(S_ATLAS, S_OBBBA, S_IRA, S_IIJA), script = SCRIPT), "tools")

# Notable changes (latest snapshot): register the cited Atlas source for each restricted/discontinued/terminated program
chg_tab <- snap[snap$date == latest & snap$change %in% c("new", "expanded", "restricted", "discontinued"), c("program_id", "name", "status", "change", "note", "source_id")]
chg_tab$src_id <- vapply(chg_tab$source_id, atlas_src, "")
wtab(chg_tab[order(chg_tab$change, chg_tab$program_id), ], "ch07_changes_since_2024.csv")
for (k in which(chg_tab$change %in% c("restricted", "discontinued"))) {
  add_fact(7, sprintf("%s: %s since 1 January 2024. %s", chg_tab$name[k], chg_tab$change[k], chg_tab$note[k]), "", "", paste0("2024-01-01 to ", latest), chg_tab$src_id[k],
           paste0("Atlas source ", chg_tab$source_id[k]), "Institutional Atlas v0.2 snapshot", chg_tab$program_id[k],
           status = hb_tools_atlas_status(progs$verification_status[match(chg_tab$program_id[k], progs$program_id)], progs$verified_by[match(chg_tab$program_id[k], progs$program_id)]),
           caveats = "Atlas snapshot note; check against the cited source.", exhibits = "FIG-T07")
}

# FIG-I10: authorization vs appropriation vs obligation vs outlay for major programs (side by side, never summed)
papp <- rd("data", "institutional_atlas", "crosswalks", "program_appropriations.csv")
preg <- rd("outputs", "institutional_atlas", "tables", "program_registry_funding.csv")
pfa <- rd("outputs", "institutional_atlas", "tables", "program_fiscal_attribution.csv")
yr1 <- function(x) { x[is.na(x)] <- ""; r <- regexpr("(19|20)[0-9]{2}", x); out <- rep(NA_real_, length(x)); out[r > 0] <- as.numeric(regmatches(x, r)); out }
law_amt <- rbind(data.frame(program_id = papp$program_id, measure = papp$fiscal_measure, amount = num(papp$amount_usd), src = papp$source_id, loc = papp$source_location, year = num(papp$fiscal_year)),
                 data.frame(program_id = preg$program_id, measure = preg$fiscal_measure, amount = num(preg$amount_usd), src = preg$source_id, loc = preg$location, year = yr1(as.character(preg$period))))
law_amt <- law_amt[law_amt$measure %in% c("authorized", "appropriated", "loan_authority") & !is.na(law_amt$amount), ]
law_amt <- law_amt[!duplicated(law_amt[, c("program_id", "measure", "amount", "loc")]), ]
law_sum_all <- stats::aggregate(amount ~ program_id + measure, law_amt, sum)
law_amt25 <- law_amt[is.na(law_amt$year) | law_amt$year <= 2025, ]
law_sum <- stats::aggregate(amount ~ program_id + measure, law_amt25, sum)
wtab(law_amt[order(law_amt$program_id, law_amt$measure, law_amt$year), ], "ch07_i10_amounts_in_law_detail.csv")
trk <- pfa[pfa$fiscal_year %in% 2022:2025 & pfa$fiscal_measure %in% c("obligated", "outlaid"), ]
trk_sum <- stats::aggregate(amount_usd ~ program_id + fiscal_measure, trk, sum)
trk_sh <- stats::aggregate(shared ~ program_id + fiscal_measure, transform(trk, shared = as.logical(shared)), any)
trk_sum$shared <- trk_sh$shared[match(paste(trk_sum$program_id, trk_sum$fiscal_measure), paste(trk_sh$program_id, trk_sh$fiscal_measure))]
names(trk_sum) <- c("program_id", "measure", "amount", "shared")
i10_all <- rbind(transform(law_sum_all, shared = FALSE, basis = "statute / Atlas appropriations crosswalk (amounts in law, all years recorded)"),
                 transform(law_sum, measure = paste0(measure, "_fy2025_or_earlier"), shared = FALSE, basis = "statute, enacted for FY2025 or earlier"),
                 transform(trk_sum, basis = "tracker account lines FY2022-FY2025 (USAspending File B)"))
i10_all$name <- progs$name[match(i10_all$program_id, progs$program_id)]
wtab(i10_all[order(i10_all$program_id, i10_all$measure), c("program_id", "name", "measure", "amount", "shared", "basis")], "ch07_i10_program_fiscal_measures.csv")
major <- unique(law_sum$program_id[law_sum$measure == "appropriated" & law_sum$amount >= 2e9])
major <- intersect(major, trk_sum$program_id)
i10 <- i10_all[i10_all$program_id %in% major & i10_all$measure %in% c("authorized", "appropriated", "obligated", "outlaid"), ]
i10g <- expand.grid(program_id = major, measure = c("authorized", "appropriated", "obligated", "outlaid"), stringsAsFactors = FALSE)
i10g <- merge(i10g, i10[, c("program_id", "measure", "amount", "shared")], all.x = TRUE)
i10g$name <- progs$name[match(i10g$program_id, progs$program_id)]
ord <- i10g[i10g$measure == "appropriated", ]; ord <- ord$program_id[order(ord$amount)]
short_nm <- function(x) hb_wrap(sub(" \\([^()]*\\)$", "", x), 46)
i10g$prog_f <- factor(short_nm(i10g$name), levels = unique(short_nm(i10g$name[match(ord, i10g$program_id)])))
i10g$meas_f <- factor(c(authorized = "Authorized\n(statute)", appropriated = "Appropriated\n(statute, to FY2025)", obligated = "Obligated\nFY2022-25", outlaid = "Outlaid\nFY2022-25")[i10g$measure],
                      levels = c("Authorized\n(statute)", "Appropriated\n(statute, to FY2025)", "Obligated\nFY2022-25", "Outlaid\nFY2022-25"))
i10g$lab <- ifelse(is.na(i10g$amount), HB_MISSING_LABEL, paste0(sprintf("%.1f", i10g$amount / 1e9), ifelse(!is.na(i10g$shared) & i10g$shared, "*", "")))
i10g$plotv <- ifelse(is.na(i10g$amount), 0, i10g$amount / 1e9)
p <- ggplot(i10g, aes(x = plotv, y = prog_f)) + geom_col(aes(fill = is.na(amount)), width = 0.65, show.legend = FALSE) +
  geom_text(aes(label = lab), hjust = -0.15, size = hb_pt(6), colour = HB_INK[["secondary"]]) +
  facet_grid(. ~ meas_f) + scale_fill_manual(values = c(`FALSE` = HB_NEIS[["blue"]], `TRUE` = HB_MISSING_FILL)) +
  scale_x_continuous(expand = expansion(mult = c(0, 0.6))) + labs(x = "USD billion (nominal)", y = NULL) +
  hb_theme(base = 8, grid = "none") + theme(axis.text.x = element_blank(), strip.text = element_text(size = 6.8), axis.text.y = element_text(size = 6.4), panel.spacing.x = unit(6, "pt"))
F10 <- character()
for (pid in major) {
  a <- law_sum$amount[law_sum$program_id == pid & law_sum$measure == "appropriated"]; o <- trk_sum$amount[trk_sum$program_id == pid & trk_sum$measure == "obligated"]
  u <- trk_sum$amount[trk_sum$program_id == pid & trk_sum$measure == "outlaid"]; sh <- any(trk_sum$shared[trk_sum$program_id == pid])
  pr <- progs[progs$program_id == pid, ]
  F10 <- c(F10, add_fact(7, sprintf("%s: %s appropriated in law for FY2025 or earlier (Atlas appropriations crosswalk); tracker account lines show %s obligated and %s outlaid in FY2022-FY2025%s.", pr$name, hb_tools_bn(a),
      hb_tools_bn(if (length(o)) o else NA), hb_tools_bn(if (length(u)) u else NA), if (sh) " (account line shared with other programs, so not program-specific)" else ""),
    round(a), "USD (nominal), appropriation (statute)", "statute; FY2022-FY2025 for tracker", atlas_src(law_amt$src[law_amt$program_id == pid & law_amt$measure == "appropriated"][1]),
    law_amt$loc[law_amt$program_id == pid & law_amt$measure == "appropriated"][1], "Institutional Atlas program_appropriations.csv + program_fiscal_attribution.csv", pid,
    caveats = "Side-by-side measures, never a sum; obligations can exceed appropriations listed when the account also carries base-year money or several programs.", exhibits = "FIG-I10"))
}
R$save(hb_figure("FIG-I10", p, i10g[, c("program_id", "name", "measure", "amount", "shared")],
  title = "Authorized, appropriated, obligated and outlaid: major federal programs side by side",
  subtitle = "Programs with at least USD 2bn appropriated in law; obligations and outlays are FY2022-FY2025 tracker account lines; * = account line shared with other programs",
  question = "For the largest recorded programs, how do amounts authorized and appropriated in law compare with what agencies obligated and paid out through FY2025?",
  units = "USD billion, nominal", period = "Amounts in law as recorded (2021-2026); obligations and outlays FY2022-FY2025", denominator = "Program-level amounts",
  source_note = paste0("Statutes as cited in the Institutional Atlas v0.2 appropriations crosswalk (data/institutional_atlas/crosswalks/program_appropriations.csv; program_registry_funding.csv, ", d_atlas, "); obligations and outlays from USAspending.gov File B via the NEIS federal spending tracker (program_fiscal_attribution.csv; tracker built ", d_tracker, ")."),
  caveats = c("Measures are shown side by side and never summed.", "Appropriations are those enacted for FY2025 or earlier (FY2026 appropriations, e.g. P.L. 119-74, are in tables/ch07_i10_program_fiscal_measures.csv); OBBBA rescissions are not netted.", "Program names are shortened (statutory citation in parentheses removed).",
              "* marks account lines shared by several Atlas programs: the obligation or outlay is the whole line, not the program's share.", "n/a = no amount recorded for that measure (not zero)."),
  verification_status = "repository_computed", explanation = "Appropriations in law are far ahead of outlays for most large IIJA and IRA programs; obligations sit in between.",
  interpretation_risks = c("Rescissions (P.L. 119-21) reduce several IRA appropriations; the crosswalk lists rescinded amounts separately where recorded.", "Loan programs' appropriations fund subsidy cost and administration, not loan principal."),
  chapter = "7", body_h = 5.4, width = 7.2, fact_ids = F10, src_ids = c(S_ATLAS, S_USA_ACCT, S_IIJA, S_IRA, S_CHIPS), script = SCRIPT), "institutions")

# ==================================================================================================================
# CHAPTER 8. US policy coverage by sector
# ==================================================================================================================
message("Chapter 8: coverage by technology and node")
psn <- rd("outputs", "institutional_atlas", "tables", "program_sector_node_all.csv")
psn$program_name <- progs$name[match(psn$program_id, progs$program_id)]
psn$status <- progs$implementation_status[match(psn$program_id, progs$program_id)]
pi_all <- tapply(pinst$instrument_id, pinst$program_id, function(x) paste(unique(x), collapse = ";"))
psn$instruments <- unname(pi_all[psn$program_id]); psn$instruments[is.na(psn$instruments)] <- ""
obs <- rd("outputs", "institutional_atlas", "tables", "program_sector_observed.csv")
ch08_list <- psn[, c("tech", "stage", "program_id", "program_name", "basis", "coverage_type", "reach", "instruments", "status", "conditions", "valid_from", "valid_to", "source_id", "source_location", "verification_status", "limitations")]
ch08_list <- ch08_list[order(match(ch08_list$tech, HB_TECH_ORDER), match(ch08_list$stage, HB_STAGE_ORDER), match(ch08_list$basis, HB_TOOLS_BASIS_ORDER), ch08_list$program_id), ]
wtab(ch08_list, "ch08_program_sector_node_list.csv")
psn11 <- psn[psn$tech %in% HB_TECH_ORDER & psn$stage %in% HB_STAGE_ORDER, ]
cellc <- as.data.frame(table(tech = psn11$tech, stage = psn11$stage, basis = psn11$basis)); cellc <- cellc[cellc$Freq > 0, ]
# distinct programs per cell and basis
cellp <- stats::aggregate(program_id ~ tech + stage + basis, psn11, function(x) length(unique(x))); names(cellp)[4] <- "n_programs"
cellw <- reshape(cellp, idvar = c("tech", "stage"), timevar = "basis", direction = "wide")
names(cellw) <- sub("^n_programs[.]", "n_", names(cellw))
for (b in HB_TOOLS_BASIS_ORDER) if (!paste0("n_", b) %in% names(cellw)) cellw[[paste0("n_", b)]] <- 0L
grid_ts <- expand.grid(tech = HB_TECH_ORDER, stage = HB_STAGE_ORDER, stringsAsFactors = FALSE)
cellw <- merge(grid_ts, cellw, all.x = TRUE)
for (b in HB_TOOLS_BASIS_ORDER) cellw[[paste0("n_", b)]][is.na(cellw[[paste0("n_", b)]])] <- 0L
ninst <- function(t, s, b) { pids <- unique(psn11$program_id[psn11$tech == t & psn11$stage == s & psn11$basis %in% b]); length(unique(pinst$instrument_id[pinst$program_id %in% pids])) }
cellw$n_instruments_formal_eligibility <- mapply(ninst, cellw$tech, cellw$stage, MoreArgs = list(b = "formal_eligibility"))
cellw$n_instruments_explicit_targeting <- mapply(ninst, cellw$tech, cellw$stage, MoreArgs = list(b = "explicit_targeting"))
obs_cell <- function(m) { x <- obs[obs$observed_measure == m, ]; a <- stats::aggregate(num(observed_amount_usd) ~ tech + stage, x, sum); names(a)[3] <- "v"; a }
oo <- obs_cell("obligated"); ol <- obs_cell("loan_principal")
cellw$atlas_observed_obligated_usd <- oo$v[match(paste(cellw$tech, cellw$stage), paste(oo$tech, oo$stage))]
cellw$atlas_observed_loan_principal_usd <- ol$v[match(paste(cellw$tech, cellw$stage), paste(ol$tech, ol$stage))]
lk <- function(m, yrs) { a <- stats::aggregate(amount ~ tech + stage, led_in[led_in$ledger == m & led_in$fiscal_year %in% yrs, ], sum); a$amount[match(paste(cellw$tech, cellw$stage), paste(a$tech, a$stage))] }
cellw$tracker_obligated_fy22_25_usd <- lk("obligated", 2022:2025)
cellw$tracker_outlaid_fy22_25_usd <- lk("outlaid", 2022:2025)
cellw$tracker_te_revenue_loss_fy25_usd <- lk("tax_expenditure_revenue_loss", 2025)
cellw$tracker_loan_face_value_fy09_26_usd <- lk("loan_face_value", 2009:2026)
# active programs per cell (any basis), and Evidence Base findings tagged to the technology and node
cellw$n_programs_active_any_basis <- mapply(function(t, s) length(unique(psn11$program_id[psn11$tech == t & psn11$stage == s & psn11$status %in% c("active", "active_legacy_only")])), cellw$tech, cellw$stage)
ebt <- stats::setNames(ebtech$neis_tech, ebtech$tech_id)
ebf$neis_techs <- vapply(ebf$technologies, function(x) { v <- unname(ebt[strsplit(x, ";")[[1]]]); paste(unique(v[!is.na(v) & nzchar(v)]), collapse = ";") }, "")
eb_cell <- function(t, s) sum(grepl(paste0("(^|;)", t, "($|;)"), ebf$neis_techs) & grepl(paste0("(^|;)", s, "($|;)"), ebf$nodes))
cellw$n_eb_findings_tech_node <- mapply(eb_cell, cellw$tech, cellw$stage)
ipsc <- rd("outputs", "institutional_atlas", "tables", "v02_ips_comparison.csv")
ipc <- function(t, s, v) sum(ipsc$tech == t & ipsc$stage == s & ipsc$comparison == v)
cellw$ips_mappings_independently_supported <- mapply(ipc, cellw$tech, cellw$stage, MoreArgs = list(v = "independently_supported"))
cellw$ips_mappings_no_independent_evidence <- mapply(ipc, cellw$tech, cellw$stage, MoreArgs = list(v = "no_independent_evidence"))
cellw <- cellw[order(match(cellw$tech, HB_TECH_ORDER), match(cellw$stage, HB_STAGE_ORDER)), ]
wtab(cellw, "ch08_tech_stage_coverage_summary.csv")
# horizontal / not-technology-specific programs
horiz <- psn[!psn$tech %in% HB_TECH_ORDER | !psn$stage %in% HB_STAGE_ORDER, c("program_id", "program_name", "tech", "stage", "sector_id", "basis", "coverage_type", "instruments", "status", "conditions")]
wtab(horiz, "ch08_horizontal_and_cross_sector_programs.csv")
# sector evidence pointers (no EVID ids: the evidence producer owns Ch6/T09)
sev <- do.call(rbind, lapply(HB_TECH_ORDER, function(t) { d <- ebf[grepl(paste0("(^|;)", t, "($|;)"), ebf$neis_techs), ]; if (!nrow(d)) return(NULL)
  data.frame(tech = t, n_findings = nrow(d), n_studies = length(unique(d$study_id)), n_us = sum(d$country == "USA"),
             causal = sum(d$evidence_type == "causal"), structural_model = sum(d$evidence_type == "structural_model"), descriptive = sum(d$evidence_type == "descriptive"),
             historical_case = sum(d$evidence_type == "historical_case"), review_other = sum(d$evidence_type %in% c("review", "other")),
             us_source_checked_causal_finding_ids = paste(utils::head(d$finding_id[d$country == "USA" & d$status_hb == "ai_source_checked" & d$evidence_type %in% c("causal", "structural_model")], 12), collapse = ";"),
             stringsAsFactors = FALSE) }))
wtab(sev, "ch08_sector_evidence_pointers.csv")

# Facts (Ch8)
F8 <- list()
n_prog_basis <- function(t, b) length(unique(psn$program_id[psn$tech == t & psn$basis == b]))
for (t in HB_TECH_ORDER) {
  fe <- n_prog_basis(t, "formal_eligibility"); et <- n_prog_basis(t, "explicit_targeting"); ou <- n_prog_basis(t, "observed_use")
  ie <- n_prog_basis(t, "indirect_enabling"); pa <- n_prog_basis(t, "potential_applicability")
  F8[[t]] <- add_fact(8, sprintf("%s: the Atlas records %d federal programs with formal eligibility, %d with explicit targeting, %d with observed use, %d indirect enabling and %d potential applicability (bases counted separately; a program can appear under several).",
                                t, fe, et, ou, ie, pa), et, "programs (explicit targeting)", paste0("as of ", d_atlas), S_ATLAS, "outputs/institutional_atlas/tables/program_sector_node_all.csv", "Institutional Atlas v0.2", paste0("tech=", t),
    caveats = "Counts of programs, not money or adequacy; Atlas records are partly ai_extracted.", exhibits = c("FIG-T08", "FIG-T13a"), headline = FALSE)
  v <- sum(cellw$tracker_obligated_fy22_25_usd[cellw$tech == t], na.rm = TRUE); te <- sum(cellw$tracker_te_revenue_loss_fy25_usd[cellw$tech == t], na.rm = TRUE)
  lf <- sum(cellw$tracker_loan_face_value_fy09_26_usd[cellw$tech == t], na.rm = TRUE)
  add_fact(8, sprintf("%s: tracked federal obligations attributed to the technology's six stages totalled %s in FY2022-FY2025; the FY2025 tax-expenditure estimate attributed to it is %s; loan face value committed FY2009-FY2026 is %s (three separate measures).",
                      t, hb_tools_bn(v), hb_tools_bn(te), hb_tools_bn(lf)), round(v), "USD (nominal), obligations", "FY2022-FY2025 / FY2025 / FY2009-FY2026", S_USA_ACCT, "USAspending File B; OTA Table 1; award transactions",
           "NEIS federal spending tracker ledger_cells.csv.gz", paste0("tech=", t), caveats = "Excludes amounts the tracker could not assign to a stage ('All'); shares are assumptions; never add the three measures.", exhibits = "FIG-T05a")
  top <- cellw[cellw$tech == t, ]; top <- top[order(-top$n_explicit_targeting, -top$n_formal_eligibility), ][1, ]
  add_fact(8, sprintf("%s: the stage with the most explicitly targeting programs in the Atlas is %s (%d explicit targeting, %d formal eligibility, %d observed use).", t, HB_STAGE_LABEL[[top$stage]], top$n_explicit_targeting, top$n_formal_eligibility, top$n_observed_use),
           top$n_explicit_targeting, "programs", paste0("as of ", d_atlas), S_ATLAS, "program_sector_node_all.csv", "Institutional Atlas v0.2", paste0("tech=", t, "; stage=", top$stage),
           caveats = "Ties broken by formal eligibility count.", exhibits = "FIG-T08")
}
empty_cells <- cellw[cellw$tech %in% HB_PRIORITY_TECH & rowSums(cellw[, paste0("n_", HB_TOOLS_BASIS_ORDER)]) == 0, ]
F8$empty <- add_fact(8, sprintf("Among the six priority technologies, %d technology-stage cells have no Atlas program under any coverage basis: %s.", nrow(empty_cells), if (nrow(empty_cells)) paste(paste(empty_cells$tech, empty_cells$stage), collapse = "; ") else "none"),
  nrow(empty_cells), "technology-stage cells", paste0("as of ", d_atlas), S_ATLAS, "program_sector_node_all.csv", "Institutional Atlas v0.2", "priority technologies",
  caveats = "No recorded program is not the same as no support (horizontal programs and tax provisions may still apply).", exhibits = "FIG-T08")
F8$ipscmp <- add_fact(8, sprintf("Of %d IPS-record-to-cell mappings compared with independent Atlas evidence, %d are independently supported and %d have no independent evidence (comparison only; no IPS scores used).",
  nrow(ipsc), sum(ipsc$comparison == "independently_supported"), sum(ipsc$comparison == "no_independent_evidence")), sum(ipsc$comparison == "independently_supported"), "mappings", paste0("as of ", d_atlas), S_ATLAS,
  "outputs/institutional_atlas/tables/v02_ips_comparison.csv", "Institutional Atlas v0.2 IPS comparison", "", caveats = "IPS mappings are used as a comparison set only; IPS strength scores are not evidence of effectiveness or adequacy.")
nobs <- length(unique(obs$program_id))
F8$obs <- add_fact(8, sprintf("%d Atlas programs carry observed-use sector mappings derived from tracker obligations or loan principal (%d obligation rows, %d loan-principal rows).", nobs, sum(obs$observed_measure == "obligated"), sum(obs$observed_measure == "loan_principal")),
  nobs, "programs", paste0("as of ", d_atlas), S_ATLAS, "outputs/institutional_atlas/tables/program_sector_observed.csv", "Institutional Atlas v0.2 / NEIS federal spending tracker", "",
  caveats = "Observed use inherits the tracker's share assumptions.", exhibits = "FIG-T13b")
F8$horiz <- add_fact(8, sprintf("%d program-sector mappings in the Atlas are horizontal or not specific to one of the 11 technologies and stages (listed in tables/ch08_horizontal_and_cross_sector_programs.csv).", nrow(horiz)),
  nrow(horiz), "mappings", paste0("as of ", d_atlas), S_ATLAS, "program_sector_node_all.csv", "Institutional Atlas v0.2", "tech not in the 11 or stage All/blank")

# FIG-T08: instruments by technology x stage, formal eligibility and explicit targeting kept separate
t08 <- rbind(transform(cellw[, c("tech", "stage")], basis = "Formal eligibility", n = cellw$n_instruments_formal_eligibility),
             transform(cellw[, c("tech", "stage")], basis = "Explicit targeting", n = cellw$n_instruments_explicit_targeting))
t08$tech_f <- factor(t08$tech, levels = rev(HB_TECH_ORDER)); t08$stage_f <- factor(hb_wrap(HB_STAGE_LABEL[t08$stage], 12), levels = hb_wrap(HB_STAGE_LABEL[HB_STAGE_ORDER], 12))
t08$basis <- factor(t08$basis, levels = c("Formal eligibility", "Explicit targeting"))
p <- ggplot(t08, aes(stage_f, tech_f, fill = ifelse(n == 0, NA, n))) + geom_tile(colour = "white", linewidth = 0.7) +
  geom_text(aes(label = n, colour = n >= 6), size = hb_pt(6.6), show.legend = FALSE) + scale_colour_manual(values = c(`TRUE` = "white", `FALSE` = HB_INK[["primary"]])) +
  facet_wrap(~basis, ncol = 2) + scale_fill_gradientn(colours = HB_SEQ, na.value = HB_INK[["faint"]], guide = "none") + scale_x_discrete(position = "top") + labs(x = NULL, y = NULL) +
  hb_theme(base = 8) + theme(axis.text.x.top = element_text(size = 5.6), strip.placement = "outside")
F8$t08 <- add_fact(8, sprintf("Counting distinct IPS instrument archetypes used by Atlas programs with formal eligibility, the best-covered cell is %s.", { z <- cellw[which.max(cellw$n_instruments_formal_eligibility), ]; sprintf("%s %s (%d instruments)", z$tech, z$stage, z$n_instruments_formal_eligibility) }),
  max(cellw$n_instruments_formal_eligibility), "instrument archetypes", paste0("as of ", d_atlas), S_ATLAS, "program_sector_node_all.csv x program_instrument.csv", "Institutional Atlas v0.2", "", exhibits = "FIG-T08")
R$save(hb_figure("FIG-T08", p, t08[, c("tech", "stage", "basis", "n")],
  title = "Number of distinct policy instruments reaching each technology and supply-chain stage",
  subtitle = "Distinct IPS instrument archetypes used by Atlas programs mapped to the cell, by coverage basis (bases kept separate)",
  question = "How many different instrument types do recorded federal programs bring to each technology and stage, by formal eligibility and by explicit targeting?",
  units = "Count of distinct instrument archetypes", period = paste0("Atlas v0.2 as of ", d_atlas), denominator = "32 IPS instrument archetypes",
  source_note = paste0("NEIS Institutional Atlas v0.2: program-sector-node mappings (outputs/institutional_atlas/tables/program_sector_node_all.csv) joined to program-instrument crosswalk (data/institutional_atlas/crosswalks/program_instrument.csv), ", d_atlas, ". Each mapping cites a statute, regulation or agency document (Atlas source register)."),
  caveats = c("Counts instrument types, not programs or dollars; a cell with many instruments is not better covered in any evaluative sense.", "Observed use, indirect enabling and potential applicability are shown in FIG-T13a and tables/ch08_tech_stage_coverage_summary.csv.",
              "Grey cells (0) mean no Atlas program with that basis is mapped to the cell; horizontal programs not mapped to a technology are excluded."),
  verification_status = "repository_computed", explanation = "Formal eligibility reaches more cells and more instrument types than explicit targeting; the widest mixes are solar deployment (10 types) and battery assembly and deployment, grid deployment and gas deployment (9 each).",
  interpretation_risks = c("Atlas program-sector mappings are partly ai_extracted.", "Do not read instrument counts as policy strength or adequacy."),
  chapter = "8", body_h = 3.6, width = 7.2, fact_ids = c(F8$t08, F8$empty), src_ids = c(S_ATLAS), script = SCRIPT), "tools")

# FIG-T13a: programs by technology and coverage basis (bases separate); FIG-T13b: programs with observed activity by tech x stage
t13 <- do.call(rbind, lapply(HB_TECH_ORDER, function(t) data.frame(tech = t, basis = HB_TOOLS_BASIS_ORDER, n = vapply(HB_TOOLS_BASIS_ORDER, n_prog_basis, 0L, t = t))))
t13$tech_f <- factor(HB_TECH_SHORT[t13$tech], levels = HB_TECH_SHORT[HB_TECH_ORDER]); t13$basis_f <- factor(HB_TOOLS_BASIS_LABEL[t13$basis], levels = HB_TOOLS_BASIS_LABEL)
p <- ggplot(t13, aes(x = tech_f, y = n, fill = basis_f)) + geom_col(position = position_dodge(width = 0.82), width = 0.78) +
  scale_fill_manual(values = stats::setNames(HB_TOOLS_BASIS_COL, HB_TOOLS_BASIS_LABEL)) + scale_y_continuous(expand = expansion(mult = c(0, 0.05))) +
  labs(x = NULL, y = "Atlas federal programs (count)") + hb_theme(base = 8, grid = "y") + theme(axis.text.x = element_text(size = 6.8))
R$save(hb_figure("FIG-T13a", p, t13[, c("tech", "basis", "n")],
  title = "Federal programs mapped to each technology, by coverage basis",
  subtitle = "Distinct Atlas v0.2 programs per technology under each of the five coverage bases (not additive across bases)",
  question = "How many recorded federal programs reach each technology through formal eligibility, explicit targeting, observed use, indirect enabling or potential applicability?",
  units = "Count of programs", period = paste0("Atlas v0.2 as of ", d_atlas), denominator = "151 Atlas programs",
  source_note = paste0("NEIS Institutional Atlas v0.2 program-sector-node mappings (outputs/institutional_atlas/tables/program_sector_node_all.csv, ", d_atlas, "); observed use derived from USAspending obligations and loan principal via the NEIS federal spending tracker."),
  caveats = c("A program can appear under several bases for the same technology; bars must not be added.", "Observed use exists only where the tracker attributes obligations or loans to the technology."),
  verification_status = "repository_computed", explanation = "Formal eligibility is widest for solar, batteries and grid (23-24 programs); explicit targeting is highest for batteries and nuclear (11 each); observed use is highest for grid, batteries and EVs (17-18).",
  interpretation_risks = c("Program counts do not measure money or reach.", "Atlas coverage of fossil-specific programs is narrower than of electro-industrial programs by design."),
  chapter = "8", body_h = 3.4, fact_ids = unlist(F8[HB_TECH_ORDER]), src_ids = c(S_ATLAS), script = SCRIPT), "tools")
t13b <- cellw[, c("tech", "stage", "n_observed_use", "atlas_observed_obligated_usd", "atlas_observed_loan_principal_usd")]
t13b$tech_f <- factor(t13b$tech, levels = rev(HB_TECH_ORDER)); t13b$stage_f <- factor(hb_wrap(HB_STAGE_LABEL[t13b$stage], 12), levels = hb_wrap(HB_STAGE_LABEL[HB_STAGE_ORDER], 12))
p <- ggplot(t13b, aes(stage_f, tech_f, fill = ifelse(n_observed_use == 0, NA, n_observed_use))) + geom_tile(colour = "white", linewidth = 0.7) +
  geom_text(aes(label = n_observed_use, colour = n_observed_use >= 8), size = hb_pt(6.8), show.legend = FALSE) + scale_colour_manual(values = c(`TRUE` = "white", `FALSE` = HB_INK[["primary"]])) +
  scale_fill_gradientn(colours = HB_SEQ, na.value = HB_INK[["faint"]], guide = "none") + scale_x_discrete(position = "top") + labs(x = NULL, y = NULL) + hb_theme(base = 8) + theme(axis.text.x.top = element_text(size = 6.6))
R$save(hb_figure("FIG-T13b", p, t13b[, c("tech", "stage", "n_observed_use", "atlas_observed_obligated_usd", "atlas_observed_loan_principal_usd")],
  title = "Federal programs with observed spending or lending activity, by technology and stage",
  subtitle = "Distinct Atlas v0.2 programs with an observed-use mapping (tracker obligations or loan principal attributed to the cell)",
  question = "In which technology-stage cells do recorded federal programs show observed obligations or loan commitments?",
  units = "Count of programs", period = paste0("Tracker FY2018-FY2026; Atlas as of ", d_atlas), denominator = "Programs with observed-use mappings",
  source_note = paste0("NEIS Institutional Atlas v0.2 observed-use mappings (outputs/institutional_atlas/tables/program_sector_observed.csv, ", d_atlas, ") derived from USAspending.gov File B obligations and award loan principal via the NEIS federal spending tracker (built ", d_tracker, ")."),
  caveats = c("Observed use inherits the tracker's program_map share assumptions.", "Dollar amounts behind each cell (obligations and loan principal, separately) are in the figure data and tables/ch08_tech_stage_coverage_summary.csv.", "0 = no observed-use mapping; tax credits are not counted as observed use."),
  verification_status = "repository_computed", explanation = "Observed activity is densest in grid deployment, EV components and deployment, and the refining stage of wind, grid and batteries.",
  interpretation_risks = c("Counts programs, not dollars.", "Absence of observed use can reflect the tracker's scope (agencies not pulled, tax credits) rather than inactivity."),
  chapter = "8", body_h = 4.0, fact_ids = c(F8$obs), src_ids = c(S_ATLAS, S_USA_ACCT, S_USA_AWD), script = SCRIPT), "tools")

# ==================================================================================================================
# Registry fragments and chapter briefs
# ==================================================================================================================
SRC <- SRC[!duplicated(SRC$src_id), ]
hb_write_fragment(FACTS, "facts", OWNER, P)
hb_write_fragment(EVID, "evidence", OWNER, P)
hb_write_fragment(SRC, "sources", OWNER, P)

meta_rows <- do.call(rbind, lapply(list.files(P$meta, pattern = "^FIG-(T0[1-8]|T13|I10)[a-z]?[.]json$", full.names = TRUE), function(f) {
  j <- jsonlite::fromJSON(f); data.frame(id = j$exhibit_id, file = ifelse(nzchar(j$png), j$png, "(metadata only)"), question = j$question, status = j$status, chapter = j$chapter, stringsAsFactors = FALSE) }))
ex_block <- function(ch) hb_tools_md_table(meta_rows[meta_rows$chapter == ch, ], c("id", "file", "question", "status"), c("FIG id", "File", "Question answered", "Status"))
facts_of <- function(ch) FACTS[FACTS$chapter == ch, ]
src_list <- function(ids) { s <- SRC[SRC$src_id %in% ids, ]; paste0("- ", s$src_id, ": ", s$title, ifelse(nzchar(s$url), paste0(" <", s$url, ">"), ""), ". ", s$locator_note) }
hdr <- function(n, title, status) c(paste0("# Chapter ", n, ". ", title), paste0("_Snapshot ", SNAP, " · producer tools · status: ", status, "_"), "")

# ---- Chapter 5 brief
ev_lines <- c("Full fields (question, intervention, method, estimate, outcome, limitations) are in the evidence registry fragment (registries/fragments/tools_evidence.csv) and tables/ch05_instrument_evidence_pointers.csv.", "",
  hb_tools_md_table(transform(EVID, instrument = sub("instrument:", "", theme), finding = hb_tools_trunc(finding, 200), cite = hb_tools_trunc(citation, 120)),
    c("evid_id", "instrument", "eb_finding_id", "cite", "country", "evidence_type", "finding", "location", "verification_status"),
    c("EVID", "Instrument", "EB finding", "Study", "Country", "Evidence type", "Reported finding (truncated)", "Location", "Status")))
fam_tab <- stats::aggregate(instrument_id ~ family, inst, function(x) paste(x, collapse = ", "))
md5 <- c(hdr(5, "The industrial policy toolkit", "ready for drafting"),
  "## Chapter scope",
  "Factual reference entries for each of the 32 instrument archetypes in the NEIS Industrial Policy Strength (IPS) taxonomy (methodology 0.9.0): definition, economic mechanism, design variants, the investment barriers the taxonomy says each is designed to address, US applications (Institutional Atlas v0.2 programs), international applications (IPS country record sets, names only), pointers to documented empirical effects (Evidence Base), measured US fiscal costs (federal spending tracker), administrative arrangements, known interactions and evidence limitations.",
  "Definitions: an *instrument archetype* is the IPS taxonomy's unit (config/industrial_policy/instruments.csv). *Intended constraints* are the taxonomy's primary/secondary constraints for each instrument; they are NEIS taxonomy judgements of design logic, not evidence. Fiscal measures (obligations, outlays, tax expenditures, loan face value, loan subsidy cost) are reported separately and never added. No ranking of instruments is made or implied.", "",
  "Full entries: `profiles/instruments/<instrument_id>.md` (one per instrument). Families (Evidence Base crosswalk; producer fallback for four archetypes):", "",
  hb_tools_md_table(fam_tab, c("family", "instrument_id"), c("Family", "Instrument archetypes")), "",
  "## Key facts", hb_tools_fact_block(facts_of("5")), "",
  "## Empirical research",
  "Ch5 carries only a short pointer list (up to three findings per instrument, chosen for record quality: AI source-checked, causal or structural design, high relevance, US case). Selection is not a judgement of effect direction or size. The synthesis by instrument family is in Chapter 6 (producer evidence). Coverage counts by evidence type are in `tables/ch05_instrument_evidence_coverage.csv`.", "",
  ev_lines, "",
  "## Exhibits", ex_block("5"), "",
  "Tables:",
  "- `tables/ch05_instrument_reference.csv`: one row per instrument: id, name, family, family_source, description, primary_mechanism, primary/secondary constraint labels, maturity and stage fit, design features, failure modes, conditionality and operational flags, counts of US programs (primary/secondary), international records and countries, Evidence Base findings and interactions. Sources SRC-3009, SRC-3008, SRC-3010, SRC-3011.",
  "- `tables/ch05_instrument_us_programs.csv`: Atlas program-instrument links with program name, primacy, financial form, status, administering institutions, eligibility, Atlas source id and verification status (SRC-3008).",
  "- `tables/ch05_instrument_international_records.csv`: non-US IPS records by archetype: country, policy id, name, status, announcement date, record status (SRC-3010). No scores.",
  "- `tables/ch05_instrument_evidence_pointers.csv` and `ch05_instrument_evidence_coverage.csv`: EVID pointers and finding counts by evidence type per instrument (SRC-3011).",
  "- `tables/ch05_instrument_interactions.csv`: Evidence Base curated interactions (INT ids) with IPS mapping of each side (SRC-3011).",
  "- `tables/ch05_instrument_us_fiscal.csv`: tracker amounts by archetype: obligations and outlays FY2022-25, FY2025 tax-expenditure revenue loss, loan face value and subsidy cost FY2009-26, each a separate measure (SRC-3000/3001/3002).", "",
  "## Relevant patterns",
  sprintf("- Atlas programs concentrate in a few archetypes: %s.", paste(utils::head(sprintf("%s (%d primary)", inst$name[order(-inst$n_us_programs_primary)], sort(inst$n_us_programs_primary, decreasing = TRUE)), 5), collapse = "; ")),
  sprintf("- %d archetypes have no Atlas federal program (%s).", length(zero_inst), paste(zero_inst, collapse = "; ")),
  sprintf("- Evidence Base findings are unevenly spread: %s carry the most mapped findings; %d archetypes have none.", paste(utils::head(ev_cov$instrument_id[order(-ev_cov$n_findings)], 4), collapse = ", "), sum(!inst$instrument_id %in% ev_cov$instrument_id)),
  "- Trade, regulatory and standards instruments have no budget line in the tracker, so their fiscal cost is not measured here (revenue effects of tariffs are out of scope).", "",
  "## Caveats and outstanding questions",
  "- The intended-constraint mapping and the fit rationales are NEIS taxonomy judgements (fit table review_status = draft). Do not present them as evidence of effectiveness.",
  "- Atlas instrument assignments are analyst classifications (`ai_extracted`); Atlas program statuses are partly `ai_extracted`.",
  "- Evidence Base mapping uses its own instrument vocabulary; several mappings are 'approximate' or 'narrower' (config/evidence_base/instrument_crosswalk.csv). R&D tax incentives and consumer purchase subsidies are filed under rd_grant_mission and investment_tax_credit respectively.",
  "- International examples are record names from IPS sets; the China set is incomplete by design and several sets are draft.",
  "- Fiscal costs are US federal only, nominal, and use tracker shares that are often assumptions. IPS 0.10.0 (draft PR #420) may revise the taxonomy; it is not in the baseline.", "",
  "## Sources", src_list(c(S_IPS, S_ATLAS, S_IPSREC, S_EB, S_USA_ACCT, S_USA_AWD, S_OTA)))
writeLines(enc2utf8(md5), file.path(P$chapters, "05_policy_toolkit.md"), useBytes = TRUE)

# ---- Chapter 7 brief
chg_md <- chg_tab[chg_tab$change %in% c("restricted", "discontinued", "expanded"), ]
md7 <- c(hdr(7, "The evolution of US industrial policy", "ready for drafting"),
  "## Chapter scope",
  "How federal support for the electro-industrial (and fossil comparator) supply chains has changed since FY2018 (FY2009 for loans): annual amounts by fiscal measure, by instrument family, by technology and supply-chain stage, manufacturing versus deployment, the IIJA, IRA and CHIPS changes, and the program landscape at 1 January 2021, 1 January 2024 and the latest Atlas date (13-14 December 2026), including programs that were new, expanded, restricted or discontinued.",
  "Measures (never added together): *authorized* (amount in authorizing law), *appropriated / budget authority* (USAspending File A), *obligated* (File B), *outlaid* (File B gross outlays), *tax expenditure revenue loss* and *tax expenditure outlays* (Treasury OTA Tables 1 and 5; first-year estimate per edition), *loan face value* (credit volume, award data) and *loan subsidy cost* (award data). Guarantees are inside loan face value (LPO 1706 and ATVM loans and guarantees). Nominal dollars, federal fiscal years.",
  "Scope: the tracker's 'in' scope = 11 technologies (plus a few buildings, industrial and hydropower lines); 'adjacent' (CCUS, bioenergy, fusion, cross-cutting RD&D, semiconductors, critical minerals other) is tabulated separately in tables/ch07_annual_by_ledger.csv. Agencies pulled: DOE, EPA, Commerce, DOT, Interior, USDA, Treasury, GSA, HUD, Ex-Im, DoD DPA (not NSF, NASA, DHS, USACE, TVA, DFC). Earliest reliable year: FY2018 for account data and tax expenditures; FY2009 for DOE loans.", "",
  "## Key facts", hb_tools_fact_block(facts_of("7")), "",
  "## Empirical research", "None compiled for this chapter (descriptive history). Evaluations of specific programs are in Chapter 6 and the instrument profiles.", "",
  "## Exhibits", ex_block("7"), "",
  "Tables:",
  "- `tables/ch07_annual_by_ledger.csv`: ledger, measure, scope (in/adjacent/out/unclassified/unmapped), fiscal_year, amount (USD), note. Source SRC-3000/3001/3002.",
  "- `tables/ch07_tax_expenditure_projections_fy2027_edition.csv`: FY2026-FY2035 projections from the latest OTA edition (projections, not estimates of actuals).",
  "- `tables/ch07_by_legislation.csv`: FY2022-25 amounts by legislation (Base, IIJA, IRA, CHIPS, Tax code) and ledger (in scope).",
  "- `tables/ch07_statutory_amounts_by_law.csv`: amounts in law by legislation and amount basis (authorization, appropriation, score), in/out of the 11-technology scope (SRC-3012).",
  "- `tables/ch07_by_instrument_archetype.csv`, `ch07_by_technology_stage.csv`, `ch07_stage_group_by_year.csv`: the series behind FIG-T04, T05a-c and T06.",
  "- `tables/ch07_snapshot_status_counts.csv`, `ch07_snapshot_change_counts.csv`, `ch07_program_snapshots.csv` (program x date: status, change, note, Atlas source, effective/valid-from/expiration dates), `ch07_changes_since_2024.csv` (with SRC ids).",
  "- `tables/ch07_i10_program_fiscal_measures.csv`: per program, authorized / appropriated / loan authority (statute) and FY2022-25 obligations and outlays (tracker) with the shared-line flag. Behind FIG-I10.", "",
  "## Relevant patterns",
  sprintf("- In-scope obligations: %s (FY2018) -> %s (FY2021) -> %s (FY2024) -> %s (FY2025).", hb_tools_bn(get_amt("obligated", 2018)), hb_tools_bn(get_amt("obligated", 2021)), hb_tools_bn(get_amt("obligated", 2024)), hb_tools_bn(get_amt("obligated", 2025))),
  sprintf("- Outlays lag obligations: FY2025 outlays %s vs obligations %s.", hb_tools_bn(get_amt("outlaid", 2025)), hb_tools_bn(get_amt("obligated", 2025))),
  sprintf("- Tax expenditures (first-year estimates) are the largest measure after FY2022: %s for FY2025; the FY2027 edition projects in-scope revenue loss declining to %s by FY2035 after P.L. 119-21.", hb_tools_bn(get_amt("tax_expenditure_revenue_loss", 2025)), hb_tools_bn(proj$amount[proj$ledger == "tax_expenditure_revenue_loss" & proj$fiscal_year == 2035])),
  sprintf("- Loan commitments jumped to %s face value in FY2025 (includes conditional commitments).", hb_tools_bn(get_amt("loan_face_value", 2025))),
  "- Program landscape: most of today's programs entered into force with IIJA (Nov 2021), CHIPS and IRA (Aug 2022); since 2024 the Atlas records restrictions and discontinuations tied to P.L. 119-21 (credit phase-outs and FEOC rules, rescissions of unobligated IRA balances), executive terminations and new trade measures (Section 232 actions).", "",
  "Programs recorded as restricted, discontinued or expanded since 1 January 2024 (Atlas notes; full list in tables/ch07_changes_since_2024.csv):", "",
  hb_tools_md_table(transform(chg_md, note = hb_tools_trunc(note, 200)), c("program_id", "name", "change", "status", "note", "src_id"), c("Program", "Name", "Change", "Status (latest)", "Atlas note", "Source")), "",
  "## Caveats and outstanding questions",
  "- **Never add across measures.** Budget authority, obligations, outlays, tax expenditures, loan face value and subsidy cost answer different questions.",
  "- **Loan face-value restatement trap.** USAspending repeats face value on every modification; the tracker uses each award's latest non-zero transaction (DOE: USD 157.5bn, not 241bn). Conditional commitments (FY2025-26) are included; Ex-Im Project Vault may be double-recorded; ANDP Holdco's USD 17.5bn of 2026 conditional commitments is unclassified by technology.",
  "- **Shares are often assumptions.** Technology, stage and archetype splits of mixed account lines (EERE IIJA catch-all, EPA 'UNKNOWN' program activity) and of tax credits come from program_map / tax_expenditure_map shares marked low confidence.",
  "- **Snapshot coverage bias.** The Atlas lists today's programs; older programs that ended before 2021 are missing, so the 2021 snapshot is not a full 2021 inventory. 24-25 programs have unknown status at the latest date.",
  "- **Rescissions.** OBBBA (P.L. 119-21) rescissions appear as budget-authority adjustments, not a separate column; IRA budget authority after rescission (tracker 22.9bn vs GAO 22.0bn, DOE).",
  "- **No authorization series.** Authorizations appear only as amounts in law (statutory table, RMI 2022) and in FIG-I10; there is no annual authorization ledger.",
  "- Discrepancy recorded: the Atlas program fiscal attribution gives NEVI/CFI (US-NEVI-CFI) USD 20.6bn of FY2022-25 obligations (account line, not flagged shared), against USD 7.5bn appropriated and the tracker methodology's File C figure of USD 1.30bn of NEVI obligations FY2022-25; the account line (069-8083 and related) evidently carries more than NEVI/CFI. Treat the FIG-I10 NEVI bars as account-level.",
  "- Discrepancy recorded: IIJA budget authority for DOE through FY2025 is USD 47.0bn in File A (obligation-mix split) vs USD 63.8bn cumulative DEFC budgetary resources vs GAO USD 56.0bn (tracker methodology section 3).", "",
  "## Sources", src_list(c(S_USA_ACCT, S_USA_AWD, S_OTA, S_IIJA, S_IRA, S_CHIPS, S_OBBBA, S_GAO, S_ATLAS, S_RMI)))
writeLines(enc2utf8(md7), file.path(P$chapters, "07_policy_evolution.md"), useBytes = TRUE)

# ---- Chapter 8 brief
tech_lines <- unlist(lapply(HB_TECH_ORDER, function(t) {
  cw <- cellw[cellw$tech == t, ]
  tp <- psn[psn$tech == t & psn$basis == "explicit_targeting", ]; tp <- tp[!is.na(tp$program_id) & !duplicated(tp$program_id), ]
  tp$program_name <- ifelse(is.na(tp$program_name), tp$program_id, tp$program_name)
  c(paste0("### ", t),
    hb_tools_md_table(transform(cw, stage = HB_STAGE_LABEL[stage], obl = hb_tools_bn(tracker_obligated_fy22_25_usd, 2), te = hb_tools_bn(tracker_te_revenue_loss_fy25_usd, 2), lfv = hb_tools_bn(tracker_loan_face_value_fy09_26_usd, 2)),
      c("stage", "n_formal_eligibility", "n_explicit_targeting", "n_observed_use", "n_indirect_enabling", "n_potential_applicability", "n_programs_active_any_basis", "obl", "te", "lfv", "n_eb_findings_tech_node"),
      c("Stage", "Formal elig.", "Explicit target.", "Observed use", "Indirect", "Potential", "Active programs (any basis)", "Obligations FY22-25", "Tax exp. FY25", "Loan face value FY09-26", "EB findings (tech x node)")),
    paste0("Explicitly targeting programs (", nrow(tp), "): ", if (nrow(tp)) paste(sprintf("%s [%s; %s]", tp$program_name, tp$status, tp$instruments), collapse = "; ") else "none recorded", "."), "")
}))
md8 <- c(hdr(8, "US policy coverage by sector", "ready for drafting"),
  "## Chapter scope",
  "For each of the 11 technologies and six supply-chain stages: which instruments and named federal programs apply, on what basis, with what eligibility conditions, what observed activity and recorded expenditure, current status, and pointers to sector-specific evidence.",
  "Coverage bases (Institutional Atlas v0.2), always kept separate: *formal eligibility* (the cell's activity qualifies under the program's legal terms), *explicit targeting* (the statute or program names the technology or node), *observed use* (tracker obligations or loans actually attributed to the cell), *indirect enabling* (the program supports a precondition such as transmission), *potential applicability* (could apply; not established). IPS record mappings are used only as a comparison set; IPS strength scores are not used and are not evidence of effectiveness or adequacy.", "",
  "## Key facts", hb_tools_fact_block(facts_of("8")), "",
  "## Empirical research", "Sector-specific evidence pointers (counts of Evidence Base findings by technology and evidence type, and the AI-source-checked US causal/structural finding ids) are in `tables/ch08_sector_evidence_pointers.csv`. EVID records and synthesis are owned by Chapter 6 (producer evidence); instrument-level pointers are in Chapter 5 (EVID-3000 onward).", "",
  "## Exhibits", ex_block("8"), "",
  "Tables:",
  "- `tables/ch08_program_sector_node_list.csv`: the full program list per technology x stage: program id and name, basis, coverage type, reach, instruments (IPS archetypes), status, eligibility conditions text, valid from/to, Atlas source id and location, verification status, limitations (SRC-3008 + Atlas sources).",
  "- `tables/ch08_tech_stage_coverage_summary.csv`: per cell: distinct programs under each basis; distinct instruments (formal eligibility; explicit targeting); Atlas observed obligations and loan principal; tracker obligations and outlays FY2022-25, tax-expenditure revenue loss FY2025, loan face value FY2009-26 (each its own column; never add); active programs; Evidence Base findings tagged to the tech and node; IPS comparison counts.",
  "- `tables/ch08_horizontal_and_cross_sector_programs.csv`: horizontal programs and mappings outside the 11 x 6 grid.",
  "- `tables/ch08_sector_evidence_pointers.csv`: Evidence Base finding counts per technology by evidence type and selected finding ids.", "",
  "## Relevant patterns",
  sprintf("- Explicit targeting is concentrated: %s.", paste(sprintf("%s %d", HB_TECH_ORDER, vapply(HB_TECH_ORDER, n_prog_basis, 0L, b = "explicit_targeting")), collapse = "; ")),
  sprintf("- %d priority-technology cells have no program under any basis (%s).", nrow(empty_cells), if (nrow(empty_cells)) paste(paste(empty_cells$tech, empty_cells$stage), collapse = "; ") else "none"),
  "- Observed activity (programs with tracker-attributed obligations or loans) is densest in grid deployment (9 programs), EV components (7) and EV deployment (6).", "",
  "## Per-technology coverage", tech_lines,
  "## Caveats and outstanding questions",
  "- Atlas program-sector mappings: 391 source_checked (AI pass) and 227 ai_extracted of 618; none researcher-verified.",
  "- Observed use and dollar columns inherit the tracker's share assumptions; tax credits are not 'observed use'.",
  "- Horizontal programs (e.g. general manufacturing, export finance) reach many cells without a technology mapping and are listed separately.",
  "- IPS comparison: many IPS mappings have no independent Atlas evidence (see FACT on v02_ips_comparison); this is a coverage-check result, not a policy assessment.", "",
  "## Sources", src_list(c(S_ATLAS, S_USA_ACCT, S_USA_AWD, S_OTA, S_EB)))
writeLines(enc2utf8(md8), file.path(P$chapters, "08_sector_policy_coverage.md"), useBytes = TRUE)

message(sprintf("Done: %d facts, %d evidence, %d sources, %d instrument profiles.", nrow(FACTS), nrow(EVID), nrow(SRC), nrow(inst)))
