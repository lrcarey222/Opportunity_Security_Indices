# US Industrial Policy Handbook 2027 research pack: producer "institutions" (chapters 10-13; exhibits I01-I09, I11, I12).
#
# Rebuilds the Institutional Atlas v0.2 in memory from data/institutional_atlas (same inputs as scripts/71 and 73), reads
# the Evidence Base (audit findings, institutional cases) and the IPS country sets (programme names and owning
# institutions only, never scores), then writes under outputs/handbook_research_pack/:
#   figures/institutions/FIG-I*.png|svg, figure_data/FIG-I*.csv, figures/_meta/FIG-I*.json
#   tables/ch10_*.csv, ch11_*.csv, ch12_*.csv, ch13_*.csv
#   profiles/institutions/<institution_id>.md
#   chapters/10_institutional_landscape.md, 11_integrated_sector_maps.md, 12_congressional_jurisdictions.md,
#            13_international_institutions.md
#   registries/fragments/institutions_{facts,evidence,sources}.csv
# Fiscal values come only from outputs/federal_spending through the Atlas fiscal attribution (ia_program_fiscal) and from
# the Atlas financial_position records; measures are never added together.
#
# Usage (repo root): Rscript scripts/77_handbook_institution_exhibits.R      (about 3-4 minutes)

for (p in c("yaml", "jsonlite", "ggplot2", "ragg", "svglite", "systemfonts")) if (!requireNamespace(p, quietly = TRUE)) stop("Package '", p, "' is required.")
local({
  fa <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  here <- if (length(fa)) dirname(normalizePath(sub("^--file=", "", fa[1]), winslash = "/")) else "scripts"
  source(file.path(here, "utils", "handbook_io.R"), local = FALSE)
  source(file.path(here, "utils", "institutional_atlas_io.R"), local = FALSE)
})
root <- hb_find_root()
P <- hb_paths(root)
ia_source_engine(root)
hb_source_engine(root)
source(file.path(root, "R", "handbook", "hb_institutions.R"), local = FALSE)
OWNER <- "institutions"
SCRIPT <- "scripts/77_handbook_institution_exhibits.R"
SNAP <- "2026-12-14"
R <- hb_renderer(P)
FAM <- R$family

cat("Compiling the Institutional Atlas v0.2 ...\n")
inp <- ia_read_inputs(root)
ev <- ia_read_evidence_index(root)
comp <- ia_compile(inp)
comp$registry_funding <- ia_registry_funding(inp$programs, comp$xw$program_appropriations)
AS_OF <- inp$vocab$as_of
fiscal <- ia_program_fiscal(comp, inp$fedspend)
observed <- ia_observed_cells(fiscal)
views <- ia_build_views(comp, fiscal, observed)
legis <- comp$xw$legislation_committee
if (!nrow(legis) && !is.null(inp$congress$bill_committees)) legis <- inp$congress$bill_committees
v02 <- ia_v02_tables(comp, inp, legis)
I <- comp$registries$institutions; A <- comp$registries$authorities; PG <- comp$registries$programs
C <- comp$registries$committees; L <- comp$registries$legislation; ARR <- comp$registries$arrangements
raw_inst <- stats::setNames(inp$institutions, vapply(inp$institutions, function(r) r[["institution_id"]], ""))
iname <- function(id) { v <- I$name[match(id, I$institution_id)]; ifelse(is.na(v), id, v) }
ilab <- function(id) { a <- I$acronym[match(id, I$institution_id)]; ifelse(is.na(a), iname(id), a) }
pname <- function(id) { v <- PG$name[match(id, PG$program_id)]; ifelse(is.na(v), id, v) }
mtime <- function(f) format(file.info(f)$mtime, "%Y-%m-%d")
ATLAS_DATE <- mtime(file.path(root, "data", "institutional_atlas", "institutions.yml"))
# Build date from the tracker README (file mtimes reflect the checkout, not the build).
FS_DATE <- local({ r <- readLines(file.path(root, "outputs", "federal_spending", "README.md"), warn = FALSE)
  m <- regmatches(r, regexpr("[0-9]{4}-[0-9]{2}-[0-9]{2}", r)); if (length(m)) m[1] else mtime(file.path(root, "outputs", "federal_spending", "file_b_lines.csv.gz")) })
EB_DATE <- mtime(file.path(root, "data", "evidence_base", "curated", "institutional_cases.yml"))
ATLAS_NOTE <- sprintf("NEIS US Industrial Policy Institutional Atlas v0.2 (data/institutional_atlas, records as of %s; origin/main a8074fc2)", AS_OF)

# ---------------------------------------------------------------------------------------------------------------------
# Source registry: keys "atlas:<source_id>", "eb:<study_id>", "neis:<dataset>"; SRC ids assigned at the end, in order of use.
# ---------------------------------------------------------------------------------------------------------------------
atlas_src <- comp$sources
if (is.null(atlas_src) || !nrow(atlas_src)) atlas_src <- inp$sources
NEIS_SRC <- list(
  `neis:atlas` = list(type = "dataset", author = "NEIS Center", year = "2026", title = "US Industrial Policy Institutional Atlas v0.2",
                      publisher = "NEIS Center (RMI)", url = "", locator = "data/institutional_atlas/*.yml, crosswalks/*.csv; outputs/institutional_atlas/tables",
                      notes = sprintf("Records as of %s; AI-provisional, not researcher-verified. Methodology: docs/institutional_atlas/METHODOLOGY.md.", AS_OF)),
  `neis:fedspend` = list(type = "dataset", author = "NEIS Center", year = "2026", title = "NEIS federal spending tracker (USAspending File B, award and tax-expenditure extracts)",
                         publisher = "NEIS Center (RMI)", url = "https://www.usaspending.gov/", locator = "outputs/federal_spending/*.csv.gz",
                         notes = sprintf("Built %s from 96a00f15; attributed to Atlas programs by ia_program_fiscal (Atlas v0.2).", FS_DATE)),
  `neis:eb` = list(type = "dataset", author = "NEIS Center", year = "2026", title = "NEIS Industrial Policy Evidence Base (studies, findings, institutional cases)",
                   publisher = "NEIS Center (RMI)", url = "", locator = "data/evidence_base/studies; data/evidence_base/curated/institutional_cases.yml",
                   notes = "AI-provisional; findings carry their own extraction status (draft_extraction, abstract_reviewed, source_checked)."),
  `neis:ips` = list(type = "dataset", author = "NEIS Center", year = "2026", title = "NEIS Industrial Policy Strength country policy records (programme names and owners only)",
                    publisher = "NEIS Center (RMI)", url = "", locator = "data/reference/industrial_policy/<iso3>/records.yml",
                    notes = "IPS methodology 0.9.0 country sets (#384/#404). Only policy names, owners, instrument archetypes and status are used here; no IPS scores."),
  `neis:billstatus` = list(type = "dataset", author = "US Government Publishing Office", year = "2026", title = "GovInfo Bill Status (BILLSTATUS) XML bulk data, 119th Congress",
                           publisher = "US Government Publishing Office", url = "https://www.govinfo.gov/bulkdata/BILLSTATUS",
                           locator = "Parsed into data/institutional_atlas/sources/congress/bill_status.csv, bill_committees.csv, bill_actions.csv",
                           notes = "Pulled by scripts/70_pull_atlas_congress.R; committee activity per bill."),
  `neis:congress_api` = list(type = "dataset", author = "Library of Congress", year = "2026", title = "Congress.gov API v3 committee list, 119th Congress",
                             publisher = "Library of Congress", url = "https://api.congress.gov/v3/committee/119",
                             locator = "data/institutional_atlas/sources/congress/committees_api.csv", notes = "System codes and parent committees."))
SRC_KEYS <- character()
use_src <- function(keys) {
  keys <- unique(unlist(strsplit(keys[!is.na(keys) & nzchar(keys)], ";\\s*")))
  keys <- ifelse(grepl("^(atlas|eb|neis):", keys), keys, paste0("atlas:", keys))
  new <- setdiff(keys, SRC_KEYS); SRC_KEYS <<- c(SRC_KEYS, new)
  keys
}
src_id <- function(keys) { keys <- keys[!is.na(keys) & nzchar(keys)]; if (!length(keys)) keys <- "neis:atlas"; keys <- use_src(keys); paste(sprintf("SRC-%04d", 4000 + match(keys, SRC_KEYS) - 1), collapse = ";") }
invisible(use_src(names(NEIS_SRC)))

# ---------------------------------------------------------------------------------------------------------------------
# Facts: accumulated per chapter, ids from a chapter block (ch10 4000-4299, ch11 4300-4499, ch12 4500-4699, ch13 4700-4899).
# ---------------------------------------------------------------------------------------------------------------------
FACT_BLOCK <- c(`10` = 4000, `11` = 4300, `12` = 4500, `13` = 4700)
FACTS <- list(); FN <- c(`10` = 0, `11` = 0, `12` = 0, `13` = 0)
add_fact <- function(chapter, statement, value = "", unit = "", period = "", src = "neis:atlas", location = "", dataset = "",
                     record = "", status = "repository_computed", caveats = "", exhibits = "", headline = "",
                     geography = "United States (federal)") {
  ch <- as.character(chapter); FN[ch] <<- FN[ch] + 1
  id <- sprintf("FACT-%04d", FACT_BLOCK[[ch]] + FN[[ch]])
  FACTS[[length(FACTS) + 1]] <<- hb_rows(HB_FACT_COLS, fact_id = id, chapter = ch, statement = statement, value = value, unit = unit,
    geography = geography, period = period, primary_source_id = src_id(src), source_location = location,
    dataset = if (nzchar(dataset)) dataset else ATLAS_NOTE, record_id = record, verification_status = status, caveats = caveats,
    exhibit_ids = exhibits, headline = headline)
  invisible(id)
}
facts_df <- function() do.call(rbind, FACTS)
fact_ids_where <- function(f) { d <- facts_df(); d$fact_id[f(d)] }

# =====================================================================================================================
# Chapter 10. US institutional landscape
# =====================================================================================================================
cat("Chapter 10 ...\n")
fed <- I[I$functional_group != "subnational", ]
GRP <- c(executive_coordination = "Executive coordination", industrial_energy_policy = "Industrial and energy policy",
         economic_national_security = "Economic and national security", trade = "Trade", public_finance = "Public finance",
         infrastructure_regulation_deployment = "Infrastructure, regulation and deployment",
         innovation_workforce_regional = "Innovation, workforce and regional", evaluation_oversight = "Evaluation and oversight",
         subnational = "Subnational (state institution categories)")
add_fact(10, sprintf("The Institutional Atlas v0.2 records %d federal institutions and offices plus %d categories of state institutions.",
                     nrow(fed), sum(I$functional_group == "subnational")), nrow(fed), "institutions", AS_OF,
         location = "data/institutional_atlas/institutions.yml (all records)", record = "institutions.yml",
         caveats = "Coverage is the Atlas scope (industrial policy for the electro-industrial economy); not a census of federal agencies.",
         exhibits = "FIG-I01", headline = "yes")
for (g in names(GRP)) {
  n <- sum(I$functional_group == g)
  if (n) add_fact(10, sprintf("%d Atlas institution records are classified in the '%s' functional group: %s.", n, GRP[[g]],
                              paste(ilab(I$institution_id[I$functional_group == g]), collapse = ", ")),
                  n, "institutions", AS_OF, location = "institutions.yml field functional_group", record = paste0("functional_group=", g),
                  caveats = "Functional groups are an Atlas classification used for display; an institution sits in one group only.",
                  exhibits = "FIG-I01")
}
st <- table(I$operational_status)
add_fact(10, sprintf("Of the %d institution records, %d are recorded as active, %d as active but restructured in a 2025-26 renaming or reorganisation, and %d as terminated (%s).",
                     nrow(I), st[["active"]], st[["active_restructured"]], st[["terminated"]],
                     paste(iname(I$institution_id[I$operational_status == "terminated"]), collapse = "; ")),
         st[["active_restructured"]], "institutions restructured", AS_OF, location = "institutions.yml field operational_status",
         record = "operational_status", caveats = "Status as recorded at the Atlas as-of date; several status notes record unresolved litigation or reorganisation.",
         exhibits = "FIG-I01", headline = "yes")
add_fact(10, sprintf("Institutions recorded as restructured in 2025-26: %s.", paste(iname(I$institution_id[I$operational_status == "active_restructured"]), collapse = "; ")),
         st[["active_restructured"]], "institutions", AS_OF, location = "institutions.yml fields operational_status, status_note, history",
         record = "operational_status=active_restructured", exhibits = "FIG-I01")
ls_tab <- table(A$legal_status)
add_fact(10, sprintf("The Atlas authority registry holds %d statutory and executive authorities: %s.", nrow(A),
                     paste(sprintf("%d %s", as.integer(ls_tab), gsub("_", " ", names(ls_tab))), collapse = ", ")),
         nrow(A), "authorities", AS_OF, location = "data/institutional_atlas/authorities.yml field legal_status", record = "authorities.yml",
         caveats = "Authority is recorded only from statute, regulation or executive instruments, never inferred from agency activity.",
         exhibits = "FIG-I03", headline = "yes")
ended <- A[A$legal_status %in% c("expired", "terminated", "enjoined_or_litigated", "in_force_phasing_out"), ]
for (s in c("expired", "terminated", "enjoined_or_litigated", "in_force_phasing_out")) {
  e <- ended[ended$legal_status == s, ]
  if (nrow(e)) add_fact(10, sprintf("Authorities recorded as %s: %s.", gsub("_", " ", s), paste(e$title, collapse = "; ")),
                        nrow(e), "authorities", AS_OF, location = "authorities.yml fields legal_status, expiration, status_note",
                        record = paste(e$authority_id, collapse = "; "), status = hb_inst_vs_min(e$verification_status), exhibits = "FIG-I03")
}
ps_tab <- table(PG$implementation_status)
add_fact(10, sprintf("The Atlas program registry holds %d federal programs: %s.", nrow(PG),
                     paste(sprintf("%d %s", as.integer(ps_tab), gsub("_", " ", names(ps_tab))), collapse = ", ")),
         nrow(PG), "programs", AS_OF, location = "data/institutional_atlas/programs.yml field implementation_status", record = "programs.yml",
         caveats = "'unknown' means the current implementation status was not established from a source by the as-of date.", exhibits = "FIG-I02")
add_fact(10, sprintf("The Atlas links programs to institutions through %d program-role rows (roles: %s).", nrow(comp$xw$institution_program_role),
                     paste(sprintf("%s %d", names(table(comp$xw$institution_program_role$role)), as.integer(table(comp$xw$institution_program_role$role))), collapse = ", ")),
         nrow(comp$xw$institution_program_role), "program-role rows", AS_OF, location = "crosswalks/institution_program_role.csv",
         record = "institution_program_role.csv", exhibits = "FIG-I02")

# ---- Public finance institutions ------------------------------------------------------------------------------------
PF_IDS <- c("doe_lpo", "dod_dpa_t3", "exim", "dfc", "dod_osc", "doc_chips", "usda_rus", "ffb")
fp <- v02$financial_positions
fp_fact <- character()
for (i in seq_len(nrow(fp))) {
  r <- fp[i, ]
  stt <- hb_inst_vs(I$verification_status[match(r$institution_id, I$institution_id)])
  fp_fact[i] <- add_fact(10, sprintf("%s (%s): %s, %s, %s as of %s (%s basis).", iname(r$institution_id), ilab(r$institution_id),
                                     HB_MEASURE_LABEL[[r$measure]], r$program_or_authority, hb_usd(as.numeric(r$amount_usd)), r$as_of, r$basis),
                         as.numeric(r$amount_usd), sprintf("US$ nominal (%s)", gsub("_", " ", r$measure)), paste(r$as_of, r$period),
                         src = r$source_id, location = r$location, record = sprintf("institutions.yml %s financial_position[%s]", r$institution_id, r$measure),
                         status = stt, caveats = paste0("Measure: ", gsub("_", " ", r$measure), ". Measures are not additive. ", ifelse(is.na(r$note), "", r$note)),
                         exhibits = "FIG-I04", headline = if (r$measure %in% c("statutory_ceiling", "remaining_authority")) "yes" else "")
}
fp$fact_id <- fp_fact
# dated status facts (stated with their status; not resolved here)
dpa <- A[A$authority_id == "dpa_title_iii", ]
hr1520 <- L[L$legislation_id == "hr1520-119", ]
add_fact(10, sprintf("DPA Title III authorities were due to terminate on 2026-12-11 under 50 U.S.C. 4564(a) as extended by P.L. 119-103 sec. 2004. H.R. 1520 (119th Congress) div. E sec. 110 extends the sunset to 2027-09-30; the White House reported signature on 2026-12-12 and no public law number had been published by the Atlas as-of date (legislation status: %s).",
                     hr1520$legislative_status), "2027-09-30", "sunset date (as extended, pending public law number)", "2026-12-11 to 2026-12-14",
         src = c("wh_hr1520_signed_2026_12_12", "billstatus_hr1520-119", "pl_119_103"), location = "authorities.yml dpa_title_iii status_note; legislation.yml hr1520-119",
         record = "dpa_title_iii; hr1520-119", status = hb_inst_vs(dpa$verification_status),
         caveats = "Status 'signed_awaiting_public_law': the extension is recorded as signed on the basis of a White House statement; verify the P.L. number and enrolled text before publication.",
         exhibits = "FIG-I03;FIG-I04", headline = "yes")
add_fact(10, "Each DPA Title III action over $50 million in aggregate per industrial-resource shortfall requires 30 days' notice to Congress and, absent a waiver, an Act of Congress (50 U.S.C. 4533(a)(6)); the requirements of 4533(a)(1)-(6) are waivable during a declared national emergency.",
         "50000000", "US$ threshold per shortfall", AS_OF, src = "uscode_50_4533", location = "authorities.yml dpa_title_iii authorization_limits",
         record = "dpa_title_iii", status = hb_inst_vs(dpa$verification_status))
exa <- A[A$authority_id == "exim_act_1945", ]
add_fact(10, "The Export-Import Bank's authority to approve new transactions runs to close of business 2026-12-31 (12 U.S.C. 635f, as set by P.L. 116-94); as of 2026-12-14 the Atlas found no enacted reauthorization: H.R. 1520 contains no reference to the Bank, S. 3772 (Export-Import Bank Reauthorization Act of 2026) is recorded as introduced, and a reported five-year extension in the FY2027 NDAA agreement was not enacted.",
         "2026-12-31", "charter expiry date", AS_OF, src = c("uscode_12_635f", "pl_116_94", "billstatus_hr1520-119", "hfsc_dem_exim_ndaa27_release"),
         location = "authorities.yml exim_act_1945 expiration and status_note; institutions.yml exim status_note", record = "exim_act_1945; exim; s3772-119",
         status = hb_inst_vs(exa$verification_status), caveats = "Charter status after 2026-12-31 is open at the snapshot date; the Bank may continue to hold and administer prior obligations (12 U.S.C. 635f).",
         exhibits = "FIG-I04", headline = "yes")
add_fact(10, "EXIM aggregate outstanding loans, guarantees and insurance may not exceed $135 billion for each of FY2020-FY2027; the cap is frozen if the default rate reaches 2 percent, and a 5 percent reserve requirement applies (12 U.S.C. 635e).",
         135e9, "US$ exposure cap", "FY2020-FY2027", src = "uscode_12_635e", location = "authorities.yml exim_act_1945 authorization_limits",
         record = "exim_act_1945", status = hb_inst_vs(exa$verification_status), exhibits = "FIG-I04")
bld <- A[A$authority_id == "build_act_2018", ]
add_fact(10, "DFC authorities under BUILD Act title II lapsed on 2025-10-05 under the original 22 U.S.C. 9624(a), were applied to 2026-01-30 by P.L. 119-37 and were extended to 2031-12-31 by P.L. 119-60 sec. 8744 (enacted 2025-12-18), which also raised DFC's maximum contingent liability from $60 billion to $205 billion (sec. 8753).",
         205e9, "US$ maximum contingent liability", "2025-10-05 to 2031-12-31", src = c("pl_119_60", "uscode_22_9624", "uscode_22_9633", "pl_119_37"),
         location = "authorities.yml build_act_2018 expiration, status_note, authorization_limits", record = "build_act_2018; dfc",
         status = hb_inst_vs(bld$verification_status), exhibits = "FIG-I04", headline = "yes")
osc <- A[A$authority_id == "osc_10usc149", ]
add_fact(10, "The Office of Strategic Capital's authority to make new loans, loan guarantees and technical assistance under 10 U.S.C. 149(e) expires on 2028-10-01; each P.L. 119-21 appropriation may subsidize gross loan and guarantee principal of up to $100 billion.",
         "2028-10-01", "authority expiry date", AS_OF, src = c("uscode_10_149", "pl_119_21"), location = "authorities.yml osc_10usc149 expiration, authorization_limits",
         record = "osc_10usc149; dod_osc", status = hb_inst_vs(osc$verification_status), exhibits = "FIG-I04")
t1706 <- A[A$authority_id == "epact05_t17_1706", ]
add_fact(10, "EPAct 2005 sec. 1706 (Energy Dominance Financing as amended by P.L. 119-21 sec. 50403) carries commitment authority for total principal of up to $250 billion through 2028-09-30 (P.L. 117-169 sec. 50144(b) as amended).",
         250e9, "US$ principal (commitment authority)", "to 2028-09-30", src = c("pl_119_21", "pl_117_169", "uscode_42_16517"),
         location = "authorities.yml epact05_t17_1706 authorization_limits, expiration", record = "epact05_t17_1706",
         status = hb_inst_vs(t1706$verification_status), caveats = "Commitment authority is loan principal (exposure), not budget cost.", exhibits = "FIG-I04")
t1703 <- A[A$authority_id == "epact05_t17_1703", ]
add_fact(10, "EPAct 2005 sec. 1703 has no statutory sunset; usable commitment authority depends on appropriations. IRA sec. 50141 commitment authority ($40 billion) lapsed on 2026-09-30 and its unobligated credit subsidy was rescinded by P.L. 119-21; FY2026 appropriations (P.L. 119-74 div. B) provide $150 million of credit subsidy for SMR and advanced nuclear loan guarantees.",
         40e9, "US$ lapsed commitment authority (IRA sec. 50141)", "FY2022-FY2026", src = c("uscode_42_16513", "pl_117_169", "pl_119_21", "pl_119_74"),
         location = "authorities.yml epact05_t17_1703 status_note, authorization_limits", record = "epact05_t17_1703",
         status = hb_inst_vs(t1703$verification_status), exhibits = "FIG-I04")
add_fact(10, "DOE's Loan Programs Office was renamed the Office of Energy Dominance Financing (EDF) in the 2025-11-20 DOE realignment; it administers EPAct 2005 Title XVII (secs. 1703 and 1706), the ATVM direct loan program (EISA 2007 sec. 136) and the Tribal Energy Loan Guarantee Program.",
         "2025-11-20", "date of renaming", AS_OF, src = c("agency_doe_org_chart_2025_11_20", "agency_doe_lpo_edf_homepage"),
         location = "institutions.yml doe_lpo former_names, statutory_mandate", record = "doe_lpo",
         status = hb_inst_vs(I$verification_status[I$institution_id == "doe_lpo"]), exhibits = "FIG-I01", headline = "yes")
# per-institution staffing, mandate and status facts (public finance + main delivery institutions)
PROFILE_IDS <- c("doe_lpo", "dod_dpa_t3", "exim", "dfc", "dod_osc", "ffb", "usda_rus", "doe", "doe_eere", "doe_mesc", "doe_oced",
                 "doe_oe", "doe_gdo", "doe_ne", "doe_arpa_e", "doe_fecm", "treasury", "treasury_irs", "doc_chips", "doc_nist",
                 "doc_eda", "doc_bis", "doc_ita", "ustr", "dot_fhwa", "joint_office", "epa", "dos", "ustda", "nsf_tip")
PROFILE_IDS <- PROFILE_IDS[PROFILE_IDS %in% I$institution_id]
for (id in PROFILE_IDS) {
  r <- raw_inst[[id]]; vs <- hb_inst_vs(I$verification_status[I$institution_id == id])
  srcs <- I$prov_source_ids[I$institution_id == id]; s1 <- hb_inst_first(strsplit(srcs %||% "", ";\\s*")[[1]], 2)
  add_fact(10, sprintf("%s (%s) statutory mandate: %s", iname(id), ilab(id), hb_inst_sentence(r[["statutory_mandate"]], 450)),
           "", "", AS_OF, src = if (all(is.na(s1))) "neis:atlas" else s1, location = sprintf("institutions.yml %s statutory_mandate", id),
           record = id, status = vs)
  add_fact(10, sprintf("%s operational status at %s: %s.%s", iname(id), AS_OF, gsub("_", " ", r[["operational_status"]]),
                       if (!is.null(r[["status_note"]])) paste0(" ", hb_inst_sentence(r[["status_note"]], 450)) else ""),
           r[["operational_status"]], "status", AS_OF, src = if (all(is.na(s1))) "neis:atlas" else s1,
           location = sprintf("institutions.yml %s operational_status, status_note", id), record = id, status = vs)
  sf <- r[["staffing"]]
  if (!is.null(sf) && !is.null(sf[["count"]]))
    add_fact(10, sprintf("%s staffing: %s FTE (%s; %s). %s", iname(id), format(sf[["count"]], big.mark = ","), sf[["as_of"]] %||% "", sf[["basis"]] %||% "",
                         hb_inst_sentence(sf[["note"]] %||% "", 300)), sf[["count"]], "FTE", sf[["as_of"]] %||% "",
             src = sf[["source_id"]] %||% "neis:atlas", location = sprintf("institutions.yml %s staffing", id), record = id,
             status = hb_inst_vs(sf[["verification_status"]] %||% "ai_extracted"),
             caveats = "Direct civilian FTE from the budget appendix where stated; contractor staff are not counted.", exhibits = "FIG-I04")
  br <- r[["budget_resources"]]
  if (length(br)) {
    b <- Filter(function(z) identical(as.numeric(z[["fiscal_year"]] %||% 0), 2026) && !is.null(z[["amount_usd"]]), br)
    if (length(b)) { b <- b[[1]]
      add_fact(10, sprintf("%s: FY2026 %s amount of %s (account %s).", iname(id), gsub("_", " ", b[["fiscal_measure"]] %||% "appropriated"),
                           hb_usd(as.numeric(b[["amount_usd"]])), b[["account_id"]] %||% "n/a"),
               as.numeric(b[["amount_usd"]]), sprintf("US$ nominal (%s)", b[["fiscal_measure"]] %||% "appropriated"), "FY2026",
               src = b[["source_id"]] %||% "neis:atlas", location = hb_inst_sentence(b[["location"]] %||% "", 300),
               record = sprintf("institutions.yml %s budget_resources", id), status = vs,
               caveats = "One FY2026 line from the institution's budget_resources; other lines exist for several institutions (see the profile). Not a total.")
    }
  }
}
# tracker by institution (I04b data)
fin_card <- ia_chart_financial(comp, fiscal, AS_OF, FAM)
fin_inst <- if (!is.null(fin_card)) fin_card$data else data.frame()
if (nrow(fin_inst)) for (id in intersect(c(PF_IDS, PROFILE_IDS), unique(fin_inst$actor_id))) {
  z <- fin_inst[fin_inst$actor_id == id, ]
  for (k in seq_len(nrow(z))) add_fact(10, sprintf("The NEIS spending tracker attributes %s of %s in FY2022-FY2025 to Atlas programs whose financier or administrator is %s.",
                                                    hb_usd(z$amount_usd[k]), gsub("_", " ", z$fiscal_measure[k]), iname(id)),
                                        z$amount_usd[k], sprintf("US$ nominal, sum FY2022-FY2025 (%s)", z$fiscal_measure[k]), "FY2022-FY2025",
                                        src = c("neis:fedspend", "neis:atlas"), location = "outputs/federal_spending (File B lines, awards, tax expenditures) via ia_program_fiscal",
                                        dataset = sprintf("NEIS federal spending tracker (built %s) attributed by Atlas v0.2", FS_DATE), record = id,
                                        caveats = "Each program is counted once, under its financier, else administrator, else allocator. Loan principal is exposure, not spending; tax expenditure is revenue loss. Measures are not additive.",
                                        exhibits = "FIG-I04b")
}

# ---- public finance comparison table (ch10_public_finance_institutions.csv) -----------------------------------------
lst <- function(id, f, max = 900) hb_inst_sentence(hb_inst_str(raw_inst[[id]][[f]]), max)
pf_tab <- do.call(rbind, lapply(PF_IDS, function(id) {
  r <- raw_inst[[id]]
  auth <- comp$xw$institution_authority[comp$xw$institution_authority$institution_id == id, "authority_id"]
  prog <- unique(comp$xw$institution_program_role$program_id[comp$xw$institution_program_role$actor_id == id &
                                                             comp$xw$institution_program_role$role %in% c("financier", "administrator")])
  ins <- unique(comp$xw$program_instrument$instrument_id[comp$xw$program_instrument$program_id %in% prog])
  pos <- fp[fp$institution_id == id, ]
  posv <- function(m) { z <- pos[pos$measure == m, ]; if (!nrow(z)) HB_MISSING_LABEL else paste(sprintf("%s: %s (%s)", z$program_or_authority, hb_usd(as.numeric(z$amount_usd)), z$as_of), collapse = " | ") }
  tr <- fin_inst[fin_inst$actor_id == id, ]
  trv <- function(m) { z <- tr$amount_usd[tr$fiscal_measure == m]; if (!length(z)) NA_real_ else sum(z) }
  sf <- r[["staffing"]]
  ci <- comp$xw$committee_institution[comp$xw$committee_institution$institution_id == id, ]
  data.frame(institution_id = id, name = iname(id), acronym = ilab(id), parent_id = r[["parent_id"]] %||% NA,
             institution_type = r[["institution_type"]], operational_status = r[["operational_status"]],
             status_note = hb_inst_sentence(r[["status_note"]] %||% NA, 900),
             statutory_mandate = hb_inst_sentence(r[["statutory_mandate"]], 900),
             authorities = paste(sprintf("%s [%s]", auth, A$legal_status[match(auth, A$authority_id)]), collapse = "; "),
             authority_expiry = paste(stats::na.omit(ifelse(!is.na(A$expiration[match(auth, A$authority_id)]) & nzchar(hb_nz(A$expiration[match(auth, A$authority_id)])), paste0(auth, ": ", A$expiration[match(auth, A$authority_id)]), NA)), collapse = " | "),
             programs_financier_or_administrator = paste(prog, collapse = "; "), instruments = paste(sort(ins), collapse = "; "),
             eligibility_restrictions = lst(id, "eligibility_restrictions"), financial_authorities = lst(id, "financial_authorities"),
             decision_authority = hb_inst_sentence(r[["decision_authority"]] %||% NA, 500),
             statutory_ceiling = posv("statutory_ceiling"), remaining_authority = posv("remaining_authority"),
             outstanding_commitments = posv("outstanding_commitments"), historical_deployment = posv("historical_deployment"),
             annual_appropriation = posv("annual_appropriation"), available_funding = posv("available_funding"),
             credit_subsidy_available = posv("credit_subsidy_available"), budget_request_not_enacted = posv("budget_request"),
             tracker_obligations_fy22_25_usd = trv("obligated"), tracker_loan_principal_fy22_25_usd = trv("loan_principal"),
             tracker_tax_expenditure_fy22_25_usd = trv("tax_expenditure_revenue_loss"),
             staffing_fte = if (!is.null(sf)) sf[["count"]] else NA, staffing_as_of = if (!is.null(sf)) sf[["as_of"]] %||% NA else NA,
             reporting_requirements = lst(id, "reporting_requirements"), international_functions = lst(id, "international_functions"),
             international_responsibilities = lst(id, "international_responsibilities"),
             congressional_committees = paste(unique(sprintf("%s (%s)", ci$committee_id, ci$relationship)), collapse = "; "),
             verification_status = I$verification_status[I$institution_id == id], conflict = I$conflict[I$institution_id == id],
             limitations = hb_inst_sentence(I$limitations[I$institution_id == id], 600),
             source_ids = I$prov_source_ids[I$institution_id == id], stringsAsFactors = FALSE)
}))
hb_write_csv(pf_tab, file.path(P$tables, "ch10_public_finance_institutions.csv"))
hb_write_csv(fp[c("fact_id", "institution_id", "name", "measure", "program_or_authority", "amount_usd", "as_of", "period", "basis", "source_id", "location", "note")],
             file.path(P$tables, "ch10_public_finance_positions.csv"))
inst_out <- I[c("institution_id", "name", "acronym", "parent_id", "institution_type", "functional_group", "operational_status", "status_note",
                "statutory_mandate", "decision_authority", "mandate_authority_ids", "international_functions", "reporting_requirements",
                "staffing", "as_of", "verification_status", "conflict", "limitations", "prov_source_ids")]
hb_write_csv(inst_out, file.path(P$tables, "ch10_institutions.csv"))
hb_write_csv(A[c("authority_id", "title", "authority_type", "usc_citation", "enacting_law", "legal_status", "expiration", "reauthorization_required",
                 "authorization_limits", "authorization_of_appropriations_through", "permitted_instruments", "decision_maker",
                 "implementing_institution_ids", "reporting_oversight", "status_note", "verification_status", "prov_source_ids")],
             file.path(P$tables, "ch10_authorities.csv"))

# ---- I11 documented implementation outcomes (audit findings linked to institutions) ---------------------------------
ie <- comp$xw$institution_evidence
au <- ie[ie$evidence_class == "descriptive_audit" & ie$evidence_ref_type == "finding", ]
au$study_id <- ev$findings$study_id[match(au$evidence_ref, ev$findings$finding_id)]
au$publisher <- ev$studies$publisher[match(au$study_id, ev$studies$study_id)]
au <- au[!is.na(au$study_id) & (grepl("^(gao|doeoig|docoig|tigta|dodoig|oig|epaoig|irs)", au$study_id) |
                                grepl("Government Accountability|Inspector General|TIGTA", au$publisher %||% "")), ]
au$eb_status <- ev$findings$verification_status[match(au$evidence_ref, ev$findings$finding_id)]
au$principal_result <- ev$findings$principal_result[match(au$evidence_ref, ev$findings$finding_id)]
au$eb_location <- ev$findings$source_location[match(au$evidence_ref, ev$findings$finding_id)]
au$title <- ev$studies$title[match(au$study_id, ev$studies$study_id)]
au$year <- ev$studies$year[match(au$study_id, ev$studies$study_id)]
au$url <- ev$studies$url[match(au$study_id, ev$studies$study_id)]
au$institution <- iname(au$institution_id)
au <- au[order(au$institution_id, au$study_id, au$evidence_ref), ]
EVIDS <- list(); EN <- 0
add_evid <- function(...) { EN <<- EN + 1; id <- sprintf("EVID-%04d", 4000 + EN); EVIDS[[length(EVIDS) + 1]] <<- hb_rows(HB_EVID_COLS, evid_id = id, ...); invisible(id) }
uf <- au[!duplicated(au$evidence_ref), ]
uf$evid_id <- NA_character_
for (i in seq_len(nrow(uf))) {
  insts <- paste(unique(au$institution[au$evidence_ref == uf$evidence_ref[i]]), collapse = "; ")
  uf$evid_id[i] <- add_evid(chapter = "10", theme = uf$theme[i], eb_study_id = uf$study_id[i], eb_finding_id = uf$evidence_ref[i],
    citation = sprintf("%s (%s). %s. %s", hb_nz(uf$publisher[i]), hb_nz(uf$year[i]), hb_nz(uf$title[i]), hb_nz(uf$url[i])),
    research_question = sprintf("Audit/review of implementation (%s)", gsub("_", " ", uf$theme[i])),
    intervention = insts, country = "USA", sector = "", period = uf$year[i] %||% "", method = "Government audit or inspector-general review (document and data review)",
    evidence_type = "audit_finding", finding = hb_inst_sentence(uf$principal_result[i] %||% uf$note[i], 900), effect_estimate = "",
    outcome = gsub("_", " ", uf$theme[i]), limitations = sprintf("Descriptive audit finding, not a causal estimate. Evidence Base extraction status: %s. %s", uf$eb_status[i], uf$limitations[i] %||% ""),
    contradictory = "", location = uf$eb_location[i] %||% uf$source_location[i], source_id = src_id(paste0("eb:", uf$study_id[i])),
    verification_status = hb_inst_vs(uf$eb_status[i]))
}
au$evid_id <- uf$evid_id[match(au$evidence_ref, uf$evidence_ref)]
hb_write_csv(au[c("evid_id", "institution_id", "institution", "theme", "evidence_ref", "study_id", "publisher", "year", "title", "url",
                  "principal_result", "eb_location", "eb_status", "verification_status")], file.path(P$tables, "ch10_documented_delivery_outcomes.csv"))
add_fact(10, sprintf("The Atlas links %d distinct GAO, inspector-general and TIGTA audit findings (%d studies) to %d institutions; the most frequent themes are %s.",
                     nrow(uf), length(unique(uf$study_id)), length(unique(au$institution_id)),
                     paste(names(utils::head(sort(table(uf$theme), decreasing = TRUE), 4)), collapse = ", ")),
         nrow(uf), "audit findings", "2005-2026", src = c("neis:eb", "neis:atlas"), location = "crosswalks/institution_evidence.csv (evidence_class=descriptive_audit)",
         dataset = "Institutional Atlas v0.2 x NEIS Industrial Policy Evidence Base", record = "institution_evidence.csv",
         caveats = "Counts reflect the audits the Evidence Base has ingested; they are not a measure of institutional performance and are not a complete audit census.",
         exhibits = "FIG-I11")

# =====================================================================================================================
# Chapter 11. Institutions x Tools x Sectors
# =====================================================================================================================
cat("Chapter 11 ...\n")
SECT <- c(critical_minerals = "Critical minerals and rare earths", batteries = "Batteries and energy storage", evs = "Electric vehicles",
          grid_equipment = "Grid equipment and electrical infrastructure", nuclear = "Nuclear energy", solar = "Solar", wind = "Wind")
allb <- c(IA_BASIS_GROUPS$formal_targeting, IA_BASIS_GROUPS$observed, IA_BASIS_GROUPS$indirect_potential)
cells_all <- ia_explode_sectors(comp$program_sector_all[comp$program_sector_all$basis %in% allb, ], comp$sectors)
cells_all$basis_group <- ifelse(cells_all$basis %in% IA_BASIS_GROUPS$formal_targeting, "formal_targeting",
                                ifelse(cells_all$basis %in% IA_BASIS_GROUPS$observed, "observed", "indirect_potential"))
roles <- comp$xw$institution_program_role
roles <- roles[roles$actor_type == "institution", ]
pi <- comp$xw$program_instrument; pa <- comp$xw$program_authority
fsum <- function(pid, m) { z <- fiscal[fiscal$program_id == pid & fiscal$fiscal_measure == m & as.integer(fiscal$fiscal_year) %in% 2022:2025, ]
  if (!nrow(z)) NA_real_ else sum(as.numeric(z$amount_usd), na.rm = TRUE) }
sec_rows <- cells_all[cells_all$sector %in% names(SECT), ]
sp <- unique(sec_rows[c("sector", "program_id", "tech", "stage", "basis", "basis_group", "verification_status", "source_id")])
prog_attr <- unique(sp["program_id"])
prog_attr$program_name <- pname(prog_attr$program_id)
prog_attr$implementation_status <- PG$implementation_status[match(prog_attr$program_id, PG$program_id)]
prog_attr$delivery_institutions <- vapply(prog_attr$program_id, function(p) { z <- roles[roles$program_id == p & roles$role %in% IA_DELIVERY_ROLES, ]
  paste(unique(sprintf("%s (%s)", z$actor_id, z$role)), collapse = "; ") }, "")
prog_attr$instruments <- vapply(prog_attr$program_id, function(p) paste(unique(pi$instrument_id[pi$program_id == p]), collapse = "; "), "")
prog_attr$authorities <- vapply(prog_attr$program_id, function(p) paste(unique(pa$authority_id[pa$program_id == p]), collapse = "; "), "")
prog_attr$tracker_obligations_fy22_25_usd <- vapply(prog_attr$program_id, fsum, 0, m = "obligated")
prog_attr$tracker_loan_principal_fy22_25_usd <- vapply(prog_attr$program_id, fsum, 0, m = "loan_principal")
prog_attr$tracker_tax_expenditure_fy22_25_usd <- vapply(prog_attr$program_id, fsum, 0, m = "tax_expenditure_revenue_loss")
sec_map <- merge(sp, prog_attr, by = "program_id")
sec_map$sector_label <- SECT[sec_map$sector]
sec_map$stage <- ifelse(sec_map$stage %in% HB_STAGE_ORDER, sec_map$stage, "All")
sec_map <- sec_map[order(match(sec_map$sector, names(SECT)), match(sec_map$stage, c(HB_STAGE_ORDER, "All")), sec_map$basis_group, sec_map$program_id), ]
hb_write_csv(sec_map[c("sector", "sector_label", "tech", "stage", "basis", "basis_group", "program_id", "program_name", "implementation_status",
                       "delivery_institutions", "instruments", "authorities", "tracker_obligations_fy22_25_usd", "tracker_loan_principal_fy22_25_usd",
                       "tracker_tax_expenditure_fy22_25_usd", "verification_status", "source_id")], file.path(P$tables, "ch11_sector_institution_map.csv"))
# technology x stage grid aligned with Chapters 3 and 8 (HB_TECH_ORDER x HB_STAGE_ORDER)
ts <- comp$program_sector_all[comp$program_sector_all$basis %in% allb & comp$program_sector_all$tech %in% HB_TECH_ORDER, ]
ts$basis_group <- ifelse(ts$basis %in% IA_BASIS_GROUPS$formal_targeting, "formal_targeting", ifelse(ts$basis %in% IA_BASIS_GROUPS$observed, "observed", "indirect_potential"))
ts <- merge(unique(ts[c("program_id", "tech", "stage", "basis_group")]), unique(roles[roles$role %in% IA_DELIVERY_ROLES, c("program_id", "actor_id")]), by = "program_id", all.x = TRUE)
grid <- expand.grid(tech = HB_TECH_ORDER, stage = c(HB_STAGE_ORDER, "All"), basis_group = names(IA_BASIS_GROUPS), stringsAsFactors = FALSE)
grid_tab <- do.call(rbind, lapply(seq_len(nrow(grid)), function(i) {
  z <- ts[ts$tech == grid$tech[i] & ts$stage == grid$stage[i] & ts$basis_group == grid$basis_group[i], ]
  data.frame(grid[i, ], n_programs = length(unique(z$program_id)), n_institutions = length(unique(stats::na.omit(z$actor_id))),
             programs = paste(sort(unique(z$program_id)), collapse = "; "), institutions = paste(sort(unique(stats::na.omit(z$actor_id))), collapse = "; "),
             stringsAsFactors = FALSE)
}))
grid_tab$stage_label <- ifelse(grid_tab$stage %in% HB_STAGE_ORDER, HB_STAGE_LABEL[grid_tab$stage], "All stages (program not stage-specific)")
hb_write_csv(grid_tab[c("tech", "stage", "stage_label", "basis_group", "n_programs", "n_institutions", "programs", "institutions")],
             file.path(P$tables, "ch11_tech_stage_institution_grid.csv"))
# international relationships by sector
arr_sec <- do.call(rbind, lapply(names(SECT), function(s) { z <- ARR[grepl(s, ARR$sectors %||% "", fixed = TRUE), ]
  if (!nrow(z)) return(NULL); data.frame(sector = s, z[c("arrangement_id", "name", "arrangement_type", "partners", "us_institution_ids", "status", "signed_date", "verification_status")], stringsAsFactors = FALSE) }))
hb_write_csv(arr_sec, file.path(P$tables, "ch11_sector_international_arrangements.csv"))
for (s in names(SECT)) {
  z <- sec_map[sec_map$sector == s, ]
  ft <- unique(z$program_id[z$basis_group == "formal_targeting"]); ob <- unique(z$program_id[z$basis_group == "observed"])
  ip <- unique(z$program_id[z$basis_group == "indirect_potential"])
  dl <- hb_inst_sector_cells(comp, s, c(IA_BASIS_GROUPS$formal_targeting, IA_BASIS_GROUPS$observed))
  tops <- if (nrow(dl)) utils::head(sort(tapply(dl$program_id, dl$actor_id, function(x) length(unique(x))), decreasing = TRUE), 6) else integer()
  ex <- sprintf("FIG-I07%s", letters[match(s, names(SECT))])
  add_fact(11, sprintf("%s: %d Atlas programs make the sector formally eligible or name it as a target, %d have documented awards, loans or obligations in it (observed use), and %d support it indirectly or could apply; the three bases are counted separately.",
                       SECT[[s]], length(ft), length(ob), length(ip)), length(ft), "programs (formal eligibility or explicit targeting)", AS_OF,
           location = "crosswalks/program_sector_node.csv via ia_explode_sectors", record = paste0("sector=", s),
           status = "repository_computed", caveats = "A program can appear under more than one basis and more than one stage. Inherited IPS mappings are excluded from Atlas coverage.",
           exhibits = paste0(ex, ";FIG-I05a;FIG-I05b"), headline = if (s %in% c("critical_minerals", "batteries")) "yes" else "")
  if (length(tops)) add_fact(11, sprintf("%s: institutions with a delivery role in the most programs (formal, targeting or observed) are %s.", SECT[[s]],
                                         paste(sprintf("%s (%d)", ilab(names(tops)), as.integer(tops)), collapse = ", ")),
                             length(unique(dl$actor_id)), "institutions with a delivery role", AS_OF, location = "crosswalks/institution_program_role.csv x program_sector_node.csv",
                             record = paste0("sector=", s), caveats = "Counts of programs, not of dollars; roles include administrator, allocator, financier, purchaser, regulator and policymaker.",
                             exhibits = ex)
  st_n <- table(factor(z$stage[z$basis_group == "formal_targeting"], levels = c(HB_STAGE_ORDER, "All")))
  st_n <- vapply(names(st_n), function(k) length(unique(z$program_id[z$basis_group == "formal_targeting" & z$stage == k])), 0L)
  add_fact(11, sprintf("%s: programs by stage on the formal-eligibility/targeting basis: %s.", SECT[[s]],
                       paste(sprintf("%s %d", c(HB_STAGE_LABEL, All = "All stages")[names(st_n)], st_n), collapse = "; ")),
           sum(st_n), "program-stage links", AS_OF, location = "tables/ch11_sector_institution_map.csv", record = paste0("sector=", s), exhibits = ex)
  ob_d <- unique(z[z$basis_group == "observed", c("program_id", "tracker_obligations_fy22_25_usd", "tracker_loan_principal_fy22_25_usd")])
  if (nrow(ob_d)) add_fact(11, sprintf("%s: observed-use programs with the largest tracker obligations FY2022-FY2025 (program totals, not sector-attributed): %s.", SECT[[s]],
                                       paste(utils::head(with(ob_d[order(-ob_d$tracker_obligations_fy22_25_usd), ], ifelse(is.na(tracker_obligations_fy22_25_usd), NA,
                                             sprintf("%s %s", program_id, hb_usd(tracker_obligations_fy22_25_usd)))) |> stats::na.omit(), 4), collapse = "; ")),
                           "", "US$ nominal obligations (program totals)", "FY2022-FY2025", src = c("neis:fedspend", "neis:atlas"),
                           location = "tables/ch11_sector_institution_map.csv tracker_obligations_fy22_25_usd", record = paste0("sector=", s),
                           caveats = "Program-level obligations across all sectors the program serves; they are not the amount spent in this sector and must not be summed across sectors.",
                           exhibits = ex)
  na <- if (!is.null(arr_sec)) sum(arr_sec$sector == s) else 0
  if (na) add_fact(11, sprintf("%s: %d international arrangements in the Atlas name the sector (%s).", SECT[[s]], na,
                               paste(utils::head(arr_sec$arrangement_id[arr_sec$sector == s], 12), collapse = ", ")),
                   na, "arrangements", AS_OF, location = "international_arrangements.yml field sectors", record = paste0("sector=", s),
                   geography = "United States and partners", exhibits = "FIG-I12a")
}
hz <- views$horizontal_programs
add_fact(11, sprintf("%d Atlas programs are horizontal (eligibility not limited by sector); they are listed separately and not spread across technology-stage cells.", nrow(hz)),
         nrow(hz), "programs", AS_OF, location = "outputs/institutional_atlas/tables/view_horizontal_programs.csv", record = "view_horizontal_programs",
         caveats = "Horizontal programs (e.g. general R&D or regional programs) can matter for every sector; omitting them from cell counts is a counting convention.")
cba <- v02$coverage_before_after
if (!is.null(cba) && nrow(cba)) hb_write_csv(cba, file.path(P$tables, "ch11_coverage_v01_v02.csv"))
ipsc <- v02$ips_comparison
if (!is.null(ipsc) && nrow(ipsc)) {
  hb_write_csv(ipsc, file.path(P$tables, "ch11_atlas_vs_ips_mapping_comparison.csv"))
  add_fact(11, sprintf("The Atlas v0.2 compares its independently sourced program-cell mappings with %d inherited IPS program-cell mappings (tables/ch11_atlas_vs_ips_mapping_comparison.csv); IPS mappings are kept for comparison only and are not Atlas coverage.", nrow(ipsc)),
           nrow(ipsc), "comparison rows", AS_OF, location = "outputs/institutional_atlas/tables/v02_ips_comparison.csv; docs/institutional_atlas/IPS_CORRECTIONS_RECOMMENDED.md",
           record = "v02_ips_comparison", caveats = "The comparison concerns cell mappings only; no IPS score is used.")
}

# =====================================================================================================================
# Chapter 12. Congressional jurisdictions
# =====================================================================================================================
cat("Chapter 12 ...\n")
cm_tab <- table(C$chamber)
C$is_sub <- !is.na(C$parent_id) & nzchar(C$parent_id)
add_fact(12, sprintf("The Atlas committee registry records %d committees and subcommittees of the 119th Congress: %d House, %d Senate and %d joint (%d full committees, %d subcommittees).",
                     nrow(C), cm_tab[["House"]], cm_tab[["Senate"]], cm_tab[["Joint"]], sum(!C$is_sub), sum(C$is_sub)),
         nrow(C), "committees", "119th Congress (2025-01-03 to 2027-01-03)", src = c("neis:congress_api", "house_rule_x_119", "senate_rule_xxv"),
         location = "data/institutional_atlas/committees.yml", record = "committees.yml", status = hb_inst_vs_min(C$verification_status),
         caveats = "119th Congress baseline; the 120th Congress convenes 2027-01-03 and every committee record needs re-verification.", exhibits = "FIG-I08;FIG-I09", headline = "yes")
ac <- comp$xw$authority_committee
bt <- table(ac$jurisdiction_basis)
BASIS_LAB <- c(formal_rule = "formal rule text", rule_interpretation = "rule interpretation", inferred = "inferred (subject matter, not named in the rule)",
               appropriations_allocation = "appropriations allocation", reported_or_markup = "reported or marked up the enacting or amending bill")
add_fact(12, sprintf("The Atlas records %d authority-committee links, by basis: %s.", nrow(ac),
                     paste(sprintf("%d %s", as.integer(bt), BASIS_LAB[names(bt)]), collapse = "; ")),
         nrow(ac), "authority-committee links", "119th Congress", location = "crosswalks/authority_committee.csv field jurisdiction_basis",
         record = "authority_committee.csv", status = "repository_computed",
         caveats = "Bases are kept separate: formal jurisdiction (rule text and interpretation), inferred links, appropriations, and actual legislative activity are different kinds of evidence.",
         exhibits = "FIG-I08", headline = "yes")
for (b in names(bt)) {
  z <- ac[ac$jurisdiction_basis == b, ]
  add_fact(12, sprintf("Authority-committee links on the basis '%s' cover %d authorities and %d committees; committees with the most such links: %s.",
                       BASIS_LAB[[b]], length(unique(z$authority_id)), length(unique(z$committee_id)),
                       paste(utils::head(names(sort(table(z$committee_id), decreasing = TRUE)), 6), collapse = ", ")),
           nrow(z), "links", "119th Congress", location = "crosswalks/authority_committee.csv", record = paste0("jurisdiction_basis=", b),
           status = hb_inst_vs_min(z$verification_status), exhibits = "FIG-I08")
}
ly <- v02$congress_function_layers
lt <- tapply(ly$n_authorities, ly$layer, length)
add_fact(12, sprintf("Committee x policy-function cells by jurisdiction layer: %s (a committee-function pair can appear in several layers).",
                     paste(sprintf("%s %d", names(lt), as.integer(lt)), collapse = "; ")),
         nrow(ly), "committee-function-layer cells", "119th Congress", location = "outputs/institutional_atlas/tables/v02_congress_function_layers.csv",
         record = "v02_congress_function_layers", exhibits = "FIG-I08")
ci <- comp$xw$committee_institution
crt <- table(ci$relationship)
add_fact(12, sprintf("The Atlas records %d committee-institution links: %s.", nrow(ci), paste(sprintf("%s %d", names(crt), as.integer(crt)), collapse = "; ")),
         nrow(ci), "committee-institution links", "119th Congress", src = c("house_rule_x_119", "senate_rule_xxv"),
         location = "crosswalks/committee_institution.csv", record = "committee_institution.csv", status = hb_inst_vs_min(ci$verification_status),
         caveats = sprintf("%d of these links are marked as inferred in their limitations (institution not named in the rule text).", sum(grepl("^Inferred", ci$limitations %||% ""))))
# executive institutions per jurisdiction: key institutions
for (id in c("doe_lpo", "exim", "dfc", "dod_dpa_t3", "dod_osc", "treasury_irs", "doc_chips", "ustr")) {
  z <- ci[ci$institution_id == id, ]
  if (nrow(z)) add_fact(12, sprintf("%s: committees with a recorded relationship are %s.", iname(id),
                                    paste(sprintf("%s [%s]", ia_committee_labels(comp, z$committee_id), z$relationship), collapse = "; ")),
                        nrow(z), "committees", "119th Congress", src = unique(stats::na.omit(z$source_id))[1:min(2, length(unique(stats::na.omit(z$source_id))))],
                        location = "crosswalks/committee_institution.csv", record = id, status = hb_inst_vs_min(z$verification_status),
                        caveats = "Relationships include inferred links (by subject matter); see tables/ch12_committee_institution.csv limitations column.")
}
# actual bill activity
lc <- legis
lc$title <- L$short_title[match(lc$legislation_id, L$legislation_id)]
lc$public_law <- L$public_law[match(lc$legislation_id, L$legislation_id)]
lc$legislative_status <- L$legislative_status[match(lc$legislation_id, L$legislation_id)]
lc$committee <- ia_committee_labels(comp, lc$committee_id)
at <- table(lc$activity)
add_fact(12, sprintf("GovInfo BILLSTATUS records parsed into the Atlas give %d committee-activity rows for %d bills: %s.", nrow(lc), length(unique(lc$legislation_id)),
                     paste(sprintf("%s %d", names(sort(at, decreasing = TRUE)), as.integer(sort(at, decreasing = TRUE))), collapse = "; ")),
         nrow(lc), "committee-activity rows", "115th-119th Congress bills of interest", src = "neis:billstatus",
         location = "data/institutional_atlas/sources/congress/bill_committees.csv; crosswalks/legislation_committee.csv", record = "legislation_committee.csv",
         status = hb_inst_vs_min(lc$verification_status), caveats = "Referral and committee activity do not establish exclusive jurisdiction; the bill list is a curated set of bills of interest (config/institutional_atlas/bills.csv), not all legislation.",
         exhibits = "FIG-I08", headline = "yes")
for (b in c("hr1-119", "s1071-119", "hr8800-119", "s4784-119", "hr7688-119", "s3772-119", "hr7037-119", "hr6562-119", "hr1520-119", "hr6938-119", "hr4776-119", "s1272-119")) {
  z <- lc[lc$legislation_id == b, ]; lr <- L[L$legislation_id == b, ]
  if (!nrow(lr)) next
  acts <- if (nrow(z)) paste(unique(sprintf("%s %s (%s)", z$activity, sub(" \\([HSJ]\\)$", "", z$committee), ifelse(is.na(z$activity_date), "date n/a", z$activity_date))), collapse = "; ") else "no committee activity recorded"
  bl <- sprintf("%s %s", c(hr = "H.R.", s = "S.", hres = "H.Res.", sres = "S.Res.", hjres = "H.J.Res.", sjres = "S.J.Res.")[[lr$bill_type]], lr$bill_number)
  add_fact(12, sprintf("%s (%s; status: %s%s): %s.", ifelse(is.na(lr$short_title), lr$title, lr$short_title), bl, gsub("_", " ", lr$legislative_status),
                       if (!is.na(lr$public_law) && nzchar(lr$public_law)) paste0(", P.L. ", lr$public_law) else "", hb_inst_sentence(acts, 600)),
           nrow(z), "committee actions", "119th Congress", src = c(paste0("billstatus_", b), "neis:billstatus"),
           location = "sources/congress/bill_committees.csv; legislation.yml", record = b, status = hb_inst_vs(lr$verification_status),
           caveats = if (lr$legislative_status != "enacted") "Pending at the snapshot; bills not enacted by 2027-01-03 die at sine die adjournment of the 119th Congress." else "")
}
lst_tab <- table(L$legislative_status)
add_fact(12, sprintf("The Atlas legislation registry holds %d acts and bills: %s.", nrow(L), paste(sprintf("%d %s", as.integer(lst_tab), gsub("_", " ", names(lst_tab))), collapse = "; ")),
         nrow(L), "acts and bills", "115th-119th Congress", location = "data/institutional_atlas/legislation.yml", record = "legislation.yml")
# appropriations subcommittees
acc <- comp$registries$accounts
apx <- views$appropriations_subcommittee_x_program
hb_write_csv(merge(apx[c("committee_id", "program_id", "bases")], data.frame(committee_id = unique(apx$committee_id), committee = ia_committee_labels(comp, unique(apx$committee_id))), by = "committee_id"),
             file.path(P$tables, "ch12_appropriations_subcommittee_programs.csv"))
add_fact(12, sprintf("The Atlas maps %d budget accounts to House and Senate appropriations subcommittees; %d Atlas programs are linked to %d appropriations subcommittees through their accounts.",
                     nrow(acc), length(unique(apx$program_id)), length(unique(apx$committee_id))),
         nrow(acc), "budget accounts", "FY2026 appropriations (119th Congress)", src = c("house_hsap00_subcommittee_jurisdiction_119", "neis:atlas"),
         location = "appropriations_accounts.yml fields house_subcommittee_id, senate_subcommittee_id; view_appropriations_subcommittee_x_program", record = "appropriations_accounts.yml",
         status = hb_inst_vs_min(acc$verification_status), exhibits = "FIG-I08")
apn <- sort(tapply(apx$program_id, apx$committee_id, function(x) length(unique(x))), decreasing = TRUE)
add_fact(12, sprintf("Appropriations subcommittees linked to the most Atlas programs: %s.", paste(sprintf("%s (%d)", ia_committee_labels(comp, names(utils::head(apn, 6))), as.integer(utils::head(apn, 6))), collapse = "; ")),
         as.integer(apn[1]), "programs", "FY2026", location = "outputs/institutional_atlas/tables/view_appropriations_subcommittee_x_program.csv", record = "view_appropriations_subcommittee_x_program")
# sector mapping per committee
sl <- v02$congress_sector_layers
for (s in names(SECT)) {
  z <- sl[sl$sector == s & sl$layer == "formal_jurisdiction", ]
  if (nrow(z)) { zz <- z[order(-z$n_programs), ]
    add_fact(12, sprintf("%s: %d committees hold formal jurisdiction (rule text or interpretation) over authorities of programs eligible for or targeting the sector; most programs: %s.",
                         SECT[[s]], length(unique(z$committee_id)), paste(sprintf("%s (%d)", ia_committee_labels(comp, utils::head(zz$committee_id, 5)), utils::head(zz$n_programs, 5)), collapse = "; ")),
             length(unique(z$committee_id)), "committees", "119th Congress", location = "outputs/institutional_atlas/tables/v02_congress_sector_layers.csv (layer=formal_jurisdiction)",
             record = paste0("sector=", s), exhibits = "FIG-I09") }
}
# 120th Congress update list
upd <- rbind(
  data.frame(record_type = "committee", record_id = C$committee_id, name = C$name, congress = C$congress,
             reason = "119th Congress record: re-verify name, system code, parent and formal jurisdiction against the 120th rules (House Rule X; Senate Rule XXV/standing orders).",
             stringsAsFactors = FALSE),
  data.frame(record_type = "legislation", record_id = L$legislation_id[L$congress == "119" & L$legislative_status != "enacted"],
             name = L$short_title[L$congress == "119" & L$legislative_status != "enacted"], congress = "119",
             reason = ifelse(L$legislative_status[L$congress == "119" & L$legislative_status != "enacted"] == "signed_awaiting_public_law",
                             "Signed per White House statement; record the public law number and enrolled text.",
                             "Not enacted at snapshot; set final status at sine die (bills die 2027-01-03) with an effective date; never delete the row."), stringsAsFactors = FALSE),
  data.frame(record_type = "authority", record_id = c("exim_act_1945", "dpa_title_iii", "dpa_title_i", "dpa_title_vii"),
             name = A$title[match(c("exim_act_1945", "dpa_title_iii", "dpa_title_i", "dpa_title_vii"), A$authority_id)], congress = "119",
             reason = c("Charter expires 2026-12-31 (12 U.S.C. 635f); record any reauthorization or lapse.",
                        rep("Sunset extended to 2027-09-30 by H.R. 1520 (signed per White House 2026-12-12); confirm public law number.", 3)), stringsAsFactors = FALSE),
  data.frame(record_type = "crosswalk", record_id = c("authority_committee.csv", "committee_institution.csv", "legislation_committee.csv"),
             name = c("Authority-committee links", "Committee-institution links", "Bill committee activity"), congress = "119",
             reason = c(sprintf("%d rows carry congress=119; add 120th rows next to them after the rules are adopted.", sum(ac$congress == "119", na.rm = TRUE)),
                        sprintf("%d rows carry congress=119; inferred links need congressional review.", sum(ci$congress == "119", na.rm = TRUE)),
                        "Add 120th bills of interest (reauthorizations, FY2028 NDAA, appropriations) to config/institutional_atlas/bills.csv and re-run scripts/70."),
             stringsAsFactors = FALSE))
hb_write_csv(upd, file.path(P$tables, "ch12_records_to_update_120th.csv"))
add_fact(12, sprintf("For the transition to the 120th Congress (convening 2027-01-03), %d Atlas records are flagged for update: %s. The procedure is staged in docs/institutional_atlas/CONGRESS_120_UPDATE.md.",
                     nrow(upd), paste(sprintf("%d %s", as.integer(table(upd$record_type)), names(table(upd$record_type))), collapse = ", ")),
         nrow(upd), "records", "as of 2026-12-14", location = "tables/ch12_records_to_update_120th.csv; docs/institutional_atlas/CONGRESS_120_UPDATE.md",
         record = "CONGRESS_120_UPDATE", caveats = "119th records are preserved; 120th records are added next to them, never overwritten.", headline = "yes")
hb_write_csv(C[c("committee_id", "congress", "chamber", "name", "committee_kind", "parent_id", "formal_jurisdiction", "rule_citation",
                 "relevant_policy_functions", "effective_date", "verification_status", "limitations", "prov_source_ids")], file.path(P$tables, "ch12_committees.csv"))
ac$authority_title <- A$title[match(ac$authority_id, A$authority_id)]
ac$committee <- ia_committee_labels(comp, ac$committee_id)
hb_write_csv(ac[c("authority_id", "authority_title", "committee_id", "committee", "congress", "jurisdiction_basis", "rule_citation", "source_id",
                  "source_location", "verification_status", "limitations")], file.path(P$tables, "ch12_authority_committee_jurisdiction.csv"))
ci$committee <- ia_committee_labels(comp, ci$committee_id); ci$institution <- iname(ci$institution_id)
hb_write_csv(ci[c("committee_id", "committee", "institution_id", "institution", "relationship", "rule_citation", "source_id", "verification_status", "limitations")],
             file.path(P$tables, "ch12_committee_institution.csv"))
hb_write_csv(lc[c("legislation_id", "title", "legislative_status", "public_law", "committee_id", "committee", "activity", "activity_date", "source_id",
                  "verification_status", "limitations")], file.path(P$tables, "ch12_bill_committee_activity.csv"))
ly$committee <- ia_committee_labels(comp, ly$committee_id)
hb_write_csv(ly[c("committee_id", "committee", "policy_function", "layer", "n_authorities", "authority_ids")], file.path(P$tables, "ch12_jurisdiction_layers_by_function.csv"))
hb_write_csv(sl, file.path(P$tables, "ch12_jurisdiction_layers_by_sector.csv"))

# =====================================================================================================================
# Chapter 13. International institutional arrangements
# =====================================================================================================================
cat("Chapter 13 ...\n")
FOCUS <- c("JPN", "KOR", "EUU", "GBR", "DEU", "FRA", "ITA", "CAN", "AUS", "IND", "MEX")
CNAME <- c(JPN = "Japan", KOR = "Korea", EUU = "European Union", GBR = "United Kingdom", DEU = "Germany", FRA = "France", ITA = "Italy",
           CAN = "Canada", AUS = "Australia", IND = "India", MEX = "Mexico")
hb_write_csv(ARR[c("arrangement_id", "name", "arrangement_type", "partners", "international_functions", "us_institution_ids", "foreign_counterparts",
                   "authority_ids", "legal_form", "status", "signed_date", "sectors", "description", "status_note", "verification_status",
                   "conflict", "limitations", "prov_source_ids")], file.path(P$tables, "ch13_international_arrangements.csv"))
att <- table(ARR$arrangement_type); ast <- table(ARR$status)
add_fact(13, sprintf("The Atlas records %d international arrangements involving US institutions: %s; by status: %s.", nrow(ARR),
                     paste(sprintf("%d %s", as.integer(att), gsub("_", " ", names(att))), collapse = ", "), paste(sprintf("%d %s", as.integer(ast), gsub("_", " ", names(ast))), collapse = ", ")),
         nrow(ARR), "arrangements", AS_OF, location = "data/institutional_atlas/international_arrangements.yml", record = "international_arrangements.yml",
         status = "repository_computed", geography = "United States and partners", exhibits = "FIG-I12a", headline = "yes",
         caveats = sprintf("%d of %d arrangement records are AI-extracted only (not source-checked).", sum(ARR$verification_status == "ai_extracted"), nrow(ARR)))
fn_all <- table(trimws(unlist(strsplit(ARR$international_functions, ";"))))
add_fact(13, sprintf("International functions recorded across the arrangements: %s.", paste(sprintf("%s %d", gsub("_", " ", names(sort(fn_all, decreasing = TRUE))), as.integer(sort(fn_all, decreasing = TRUE))), collapse = "; ")),
         length(fn_all), "function types", AS_OF, location = "international_arrangements.yml field international_functions", record = "international_functions",
         geography = "United States and partners", exhibits = "FIG-I12a")
for (cc in FOCUS) {
  z <- ARR[grepl(paste0("\\b", cc, "\\b"), ARR$partners %||% ""), ]
  if (!nrow(z)) next
  add_fact(13, sprintf("%s is a partner in %d Atlas arrangements with the United States: %s.", CNAME[[cc]], nrow(z),
                       paste(sprintf("%s (%s, %s, %s)", z$name, gsub("_", " ", z$arrangement_type), z$status, ifelse(is.na(z$signed_date), "date n/a", z$signed_date)), collapse = "; ")),
           nrow(z), "arrangements", AS_OF, src = unique(unlist(strsplit(paste(z$prov_source_ids, collapse = ";"), ";\\s*")))[1:min(3, nrow(z))],
           location = "international_arrangements.yml", record = paste(z$arrangement_id, collapse = "; "), status = hb_inst_vs_min(z$verification_status),
           geography = CNAME[[cc]], exhibits = "FIG-I12a")
}
ai_x <- comp$xw$arrangement_institution
usi <- sort(table(ai_x$institution_id), decreasing = TRUE)
add_fact(13, sprintf("US institutions most often named in international arrangements: %s.", paste(sprintf("%s (%d)", ilab(names(utils::head(usi, 8))), as.integer(utils::head(usi, 8))), collapse = ", ")),
         as.integer(usi[1]), "arrangements", AS_OF, location = "crosswalks/arrangement_institution.csv", record = "arrangement_institution.csv",
         geography = "United States and partners", exhibits = "FIG-I12a")
# IPS country records: programme names, owners, instrument archetypes (never scores)
IPS_C <- c("jpn", "kor", "gbr", "deu", "fra", "ita", "can", "aus")
ips_rows <- list()
for (cc in IPS_C) {
  f <- file.path(root, "data", "reference", "industrial_policy", cc, "records.yml")
  if (!file.exists(f)) next
  y <- yaml::read_yaml(f, handlers = list(int = function(x) as.numeric(x)))
  recs <- y$records %||% y
  for (r in recs) {
    own <- r[["evidence"]][["owner"]][["value"]] %||% NA
    ips_rows[[length(ips_rows) + 1]] <- data.frame(country = toupper(cc), policy_id = r[["policy_id"]] %||% NA, policy_name = r[["policy_name"]] %||% NA,
      owner = hb_inst_str(own), instrument_archetype = r[["instrument_archetype"]] %||% NA, status = r[["status"]] %||% NA,
      announcement_date = as.character(r[["announcement_date"]] %||% NA), source_database = r[["source_database"]] %||% NA,
      source_url = r[["source_url"]] %||% NA, source_ids = hb_inst_str(r[["source_ids"]]), record_status = r[["record_status"]] %||% NA,
      stringsAsFactors = FALSE)
  }
}
ips <- do.call(rbind, ips_rows)
hb_write_csv(ips, file.path(P$tables, "ch13_country_programme_records.csv"))
ips_own <- do.call(rbind, lapply(seq_len(nrow(ips)), function(i) { o <- hb_split_owner(ips$owner[i] %||% ""); if (!length(o)) o <- "owner not recorded"
  data.frame(country = ips$country[i], policy_id = ips$policy_id[i], owner = o, stringsAsFactors = FALSE) }))
FIN_ARCH <- c("concessional_loan", "loan_guarantee", "public_equity", "export_finance_promotion")
for (cc in toupper(IPS_C)) {
  z <- ips[ips$country == cc, ]; if (!nrow(z)) next
  oo <- sort(table(ips_own$owner[ips_own$country == cc]), decreasing = TRUE)
  add_fact(13, sprintf("%s: the NEIS country policy set holds %d programme records; owning institutions named most often are %s.", CNAME[[cc]], nrow(z),
                       paste(sprintf("%s (%d)", names(utils::head(oo, 5)), as.integer(utils::head(oo, 5))), collapse = ", ")),
           nrow(z), "programme records", "records as of 2026-12", src = "neis:ips", location = sprintf("data/reference/industrial_policy/%s/records.yml", tolower(cc)),
           dataset = "NEIS IPS country set (methodology 0.9.0); names and owners only", record = sprintf("%s/records.yml", tolower(cc)),
           status = if (all(z$record_status %in% "source_checked")) "ai_source_checked" else "ai_extracted", geography = CNAME[[cc]],
           caveats = "Records cover the 11 headline technologies x six stages; record counts reflect the scope of the NEIS policy set, not the size of national programmes.",
           exhibits = "FIG-I12b")
  fz <- z[z$instrument_archetype %in% FIN_ARCH, ]
  if (nrow(fz)) add_fact(13, sprintf("%s: public finance programmes in the country set (loans, guarantees, equity, export finance): %s.", CNAME[[cc]],
                                     hb_inst_sentence(paste(sprintf("%s [%s; owner: %s]", fz$policy_name, gsub("_", " ", fz$instrument_archetype), fz$owner), collapse = "; "), 1200)),
                         nrow(fz), "programme records", "records as of 2026-12", src = "neis:ips", location = sprintf("data/reference/industrial_policy/%s/records.yml", tolower(cc)),
                         dataset = "NEIS IPS country set (methodology 0.9.0); names and owners only", record = paste(fz$policy_id, collapse = "; "),
                         status = if (all(fz$record_status %in% "source_checked")) "ai_source_checked" else "ai_extracted", geography = CNAME[[cc]], exhibits = "FIG-I12b")
}
# Evidence Base institutional cases outside the US
ic_raw <- yaml::read_yaml(file.path(root, "data", "evidence_base", "curated", "institutional_cases.yml"))$institutional_cases
ic <- do.call(rbind, lapply(ic_raw, function(x) data.frame(case_id = x[["case_id"]], country = x[["country"]], arrangement = x[["arrangement"]],
  governance_structure = hb_inst_str(x[["governance_structure"]]), implementing_agencies = hb_inst_str(x[["implementing_agencies"]]),
  decision_authority = hb_inst_str(x[["decision_authority"]]), coordination_mechanism = hb_inst_str(x[["coordination_mechanism"]]),
  capacity_requirements = hb_inst_str(x[["capacity_requirements"]]), accountability = hb_inst_str(x[["accountability"]]),
  outcomes = hb_inst_str(x[["outcomes"]]), evidence_type = hb_inst_str(x[["evidence_type"]]),
  source_finding_ids = hb_inst_str(x[["source_finding_ids"]]), source_study_ids = hb_inst_str(x[["source_study_ids"]]), stringsAsFactors = FALSE)))
ic_int <- ic[ic$country != "USA", ]
ic_int$evid_id <- NA_character_
ETYPE <- function(x) ifelse(grepl("causal", x), "causal", ifelse(grepl("structural", x), "structural_model", ifelse(grepl("audit", x), "audit_finding",
                     ifelse(grepl("case|histor", x), "historical_case", ifelse(grepl("descriptive|associational", x), "descriptive", "other")))))
for (i in seq_len(nrow(ic_int))) {
  st1 <- trimws(strsplit(ic_int$source_study_ids[i] %||% "", ";")[[1]])[1]
  ic_int$evid_id[i] <- add_evid(chapter = "13", theme = "international institutional case", eb_study_id = ic_int$source_study_ids[i],
    eb_finding_id = paste0(ic_int$case_id[i], "; ", ic_int$source_finding_ids[i]),
    citation = sprintf("NEIS Evidence Base institutional case %s, drawing on %s", ic_int$case_id[i], ic_int$source_study_ids[i]),
    research_question = sprintf("How was '%s' organised and what outcomes are documented?", ic_int$arrangement[i]),
    intervention = ic_int$arrangement[i], country = ic_int$country[i], sector = "", period = "", method = sprintf("Synthesis of linked findings (evidence type: %s)", ic_int$evidence_type[i]),
    evidence_type = ETYPE(ic_int$evidence_type[i]), finding = hb_inst_sentence(ic_int$outcomes[i], 1200), effect_estimate = "",
    outcome = "Documented outcomes as reported in the linked studies", limitations = "AI-drafted case synthesis (2026-12-10); linked findings carry their own extraction status. The case file's US-transferability field is deliberately not reproduced.",
    contradictory = "", location = sprintf("data/evidence_base/curated/institutional_cases.yml (%s)", ic_int$case_id[i]),
    source_id = src_id(c("neis:eb", if (!is.na(st1) && nzchar(st1)) paste0("eb:", st1))), verification_status = "ai_extracted")
}
hb_write_csv(ic_int[c("evid_id", "case_id", "country", "arrangement", "governance_structure", "implementing_agencies", "decision_authority",
                      "coordination_mechanism", "capacity_requirements", "accountability", "outcomes", "evidence_type", "source_finding_ids", "source_study_ids")],
             file.path(P$tables, "ch13_institutional_cases_international.csv"))
ict <- table(ic_int$country)
add_fact(13, sprintf("The Evidence Base holds %d curated institutional cases, %d of them outside the United States (%s).", nrow(ic), nrow(ic_int),
                     paste(sprintf("%s %d", names(ict), as.integer(ict)), collapse = ", ")),
         nrow(ic_int), "institutional cases (non-US)", sprintf("file dated %s", EB_DATE), src = "neis:eb", location = "data/evidence_base/curated/institutional_cases.yml",
         dataset = "NEIS Industrial Policy Evidence Base (curated institutional cases)", record = "institutional_cases.yml", status = "ai_extracted",
         geography = "International", caveats = "AI-provisional case syntheses; each draws on a small number of studies.")

# =====================================================================================================================
# Sources fragment (all keys used so far; figures below reuse them)
# =====================================================================================================================
mk_src <- function() {
  rows <- lapply(seq_along(SRC_KEYS), function(i) {
    k <- SRC_KEYS[i]; id <- sprintf("SRC-%04d", 4000 + i - 1)
    if (k %in% names(NEIS_SRC)) { s <- NEIS_SRC[[k]]
      return(hb_rows(HB_SRC_COLS, src_id = id, type = s$type, author = s$author, year = s$year, title = s$title, publisher = s$publisher,
                     url = s$url, accessed = SNAP, locator_note = s$locator, license = "", bibtex_key = gsub("[^a-z0-9]", "", tolower(paste0("neis", sub("neis:", "", k), s$year))),
                     neis_dataset = s$title, notes = s$notes)) }
    if (startsWith(k, "eb:")) { sid <- sub("^eb:", "", k); s <- ev$studies[ev$studies$study_id == sid, ]
      if (!nrow(s)) return(hb_rows(HB_SRC_COLS, src_id = id, type = "study", title = sid, neis_dataset = "NEIS Evidence Base", notes = paste0("Evidence Base study id: ", sid, " (record not found)")))
      return(hb_rows(HB_SRC_COLS, src_id = id, type = if (grepl("^(gao|doeoig|docoig|tigta)", sid)) "audit_report" else "study", author = s$publisher[1],
                     year = s$year[1], title = s$title[1], publisher = s$publisher[1], url = s$url[1], accessed = "", locator_note = "",
                     license = "", bibtex_key = sid, neis_dataset = "NEIS Industrial Policy Evidence Base", notes = paste0("Evidence Base study id: ", sid, "; file data/evidence_base/studies/", s$file[1]))) }
    sid <- sub("^atlas:", "", k); s <- atlas_src[atlas_src$source_id == sid, ]
    if (!nrow(s)) return(hb_rows(HB_SRC_COLS, src_id = id, type = "atlas_reference", title = sid, neis_dataset = "Institutional Atlas v0.2",
                                 notes = paste0("Atlas source_id: ", sid, " (not in data/institutional_atlas/sources/sources.csv; see the record's provenance)")))
    hb_rows(HB_SRC_COLS, src_id = id, type = s$source_type[1] %||% "", author = s$publisher[1] %||% "", year = substr(s$date_published[1] %||% "", 1, 4),
            title = s$title[1], publisher = s$publisher[1] %||% "", url = s$url[1] %||% "", accessed = s$date_accessed[1] %||% "", locator_note = "",
            license = s$licence[1] %||% "", bibtex_key = gsub("[^A-Za-z0-9]", "", sid), neis_dataset = "Institutional Atlas v0.2 (data/institutional_atlas/sources/sources.csv)",
            notes = paste0("Atlas source_id: ", sid, if (!is.na(s$note[1]) && nzchar(s$note[1] %||% "")) paste0("; ", s$note[1]) else ""))
  })
  do.call(rbind, rows)
}
S_ATLAS <- src_id("neis:atlas"); S_FS <- src_id("neis:fedspend"); S_EB <- src_id("neis:eb"); S_IPS <- src_id("neis:ips"); S_BS <- src_id("neis:billstatus")

# =====================================================================================================================
# Figures
# =====================================================================================================================
cat("Figures ...\n")
FIGS <- list()
save_fig <- function(spec) { R$save(spec, "institutions"); FIGS[[spec$id]] <<- spec; invisible(spec) }
ATLAS_SRC_NOTE <- sprintf("%s; Atlas outputs regenerated by %s on %s. Primary sources are the statutes, rules, budget appendices and agency records cited in each Atlas record (tables/ch10_*.csv, source_ids).", ATLAS_NOTE, SCRIPT, SNAP)
VS_NOTE <- "Atlas records are AI-extracted or AI source-checked; none is researcher-verified."
fx <- function(f) fact_ids_where(f)

save_fig(hb_from_ia(ia_chart_architecture(comp, AS_OF, FAM), "FIG-I01", "10",
  question = "Which federal institutions make up the US industrial policy architecture, by function, and which were restructured in 2025-26?",
  units = "Institutions (count; one dot each)", period = sprintf("Status as of %s", AS_OF), source_note = ATLAS_SRC_NOTE,
  caveats = c("Functional groups are an Atlas display classification; each institution sits in one group.", "Subnational categories are omitted.", VS_NOTE),
  verification_status = "repository_computed", explanation = sprintf("The chart lists the %d federal institutions and offices in the Atlas, grouped into eight functions, with sub-agency offices indented under their parent and colour showing recorded operational status.", nrow(fed)),
  interpretation_risks = "Position on the chart conveys grouping only, not size, budget or importance. 'Restructured' covers renamings as well as substantive reorganisations.",
  title = "US industrial policy institutional architecture", fact_ids = fx(function(d) grepl("FIG-I01", d$exhibit_ids)), src_ids = S_ATLAS, script = SCRIPT))
save_fig(hb_from_ia(ia_chart_instruments_by_institution(comp, views, AS_OF, FAM), "FIG-I02", "10",
  question = "Which policy instruments does each federal institution administer, allocate, finance, purchase, regulate or set policy for, counted by Atlas programs?",
  units = "Number of Atlas programs", period = sprintf("Programs as recorded at %s", AS_OF), source_note = ATLAS_SRC_NOTE,
  caveats = c("The 30 institutions with the most program links are shown.", "A program counts once per institution-instrument pair; programs can use several instruments.", "Instrument classification is an analyst classification of each program's form (crosswalks/program_instrument.csv).", VS_NOTE),
  verification_status = "repository_computed", explanation = "Each tile counts the Atlas programs in which an institution has a delivery role and that use the instrument.",
  interpretation_risks = "Counts of programs say nothing about dollars, reach or effectiveness; a single large program counts the same as a small one.",
  fact_ids = fx(function(d) grepl("FIG-I02", d$exhibit_ids)), src_ids = S_ATLAS, script = SCRIPT))
save_fig(hb_from_ia(ia_chart_authorities(comp, views, AS_OF, FAM), "FIG-I03", "10",
  question = "Which instruments does each principal statutory authority permit, and which do its programs actually use?",
  units = "Authority x instrument cells (categorical)", period = sprintf("Legal status as of %s", AS_OF), source_note = ATLAS_SRC_NOTE,
  caveats = c("'Permitted by statute' comes from the authority registry; 'used by a program' from program-instrument links.", "Legal status in brackets is the Atlas status at the as-of date (DPA sunset extension pending a public law number; EXIM charter to 2026-12-31).", VS_NOTE),
  verification_status = "repository_computed", explanation = "Rows are authorities (with legal status), columns are instruments; fill shows whether the instrument is permitted, used, or both.",
  interpretation_risks = "A missing tile means no permission or use is recorded, not that the authority forbids the instrument.",
  fact_ids = fx(function(d) grepl("FIG-I03", d$exhibit_ids)), src_ids = S_ATLAS, script = SCRIPT))
# I04 financial positions
fpp <- fp[fp$institution_id %in% PF_IDS, ]
lab_map <- stats::setNames(ilab(unique(fpp$institution_id)), unique(fpp$institution_id))
f4 <- hb_fin_position_plot(fpp, lab_map, FAM)
f4_src <- src_id(c("neis:atlas", unique(fpp$source_id)))
save_fig(hb_figure("FIG-I04", f4$plot, f4$data, "Public finance institutions: authorities, resources and commitments",
  "Financial position by measure, as recorded in the Atlas (each panel is a different measure; never add across panels)",
  question = "What lending authority, exposure caps, appropriations, outstanding commitments and historical deployment are recorded for DOE financing (EDF/LPO), DPA Title III, the Office of Strategic Capital, EXIM, DFC and CHIPS?",
  units = "US$ billion, nominal", period = "As-of dates per bar (2022-08-09 to 2026; mostly FY2025 end, 2025-09-30)",
  source_note = sprintf("Agency budget appendices (OMB FY2027 Appendix), agency annual and quarterly reports, statutes (12 U.S.C. 635e; 22 U.S.C. 9633; P.L. 119-21; P.L. 117-167) and appropriations acts as cited per row (figure_data source_id, location); compiled in %s financial_position records (outputs/institutional_atlas/tables/v02_financial_positions.csv, %s).", ATLAS_NOTE, mtime(file.path(root, "outputs", "institutional_atlas", "tables", "v02_financial_positions.csv"))),
  caveats = c("Statutory ceilings and remaining authority are loan principal or exposure limits, not budget cost; only credit subsidy is budget cost.", "Budget requests are not enacted.", "No financial position record exists for USDA RUS or FFB; DPA Title III has no staffing or reporting record.", "EXIM charter expires 2026-12-31; DPA Title III sunset extension to 2027-09-30 awaits a public law number.", VS_NOTE),
  verification_status = "ai_source_checked", explanation = "Bars show each recorded financial position, one panel per measure, labelled with the institution, the program or authority and the as-of date.",
  interpretation_risks = "Bars in different panels measure different things (exposure caps, commitments, appropriations, requests) and cannot be compared or added. As-of dates differ across bars.",
  denominator = "None (levels)", chapter = "10", body_h = f4$body_h, width = f4$width, fact_ids = fp$fact_id[fp$institution_id %in% PF_IDS], src_ids = f4_src, script = SCRIPT))
save_fig(hb_from_ia(fin_card, "FIG-I04b", "10",
  question = "How much did federal programs obligate, commit as loan principal, or forgo as tax expenditure in FY2022-FY2025, attributed to the institution that finances or administers them?",
  units = "US$ billion, nominal, sum FY2022-FY2025, by measure", period = "FY2022-FY2025",
  source_note = sprintf("USAspending File B (obligations by account), USAspending award data (loan face value) and Treasury tax-expenditure estimates, compiled in the NEIS federal spending tracker (outputs/federal_spending, built %s from 96a00f15) and attributed to Atlas v0.2 programs by ia_program_fiscal.", FS_DATE),
  caveats = c("Each program is attributed to one institution (financier, else administrator, else allocator).", "Loan principal is exposure, not spending; tax expenditure is revenue loss; the three panels must not be added.", "Programs outside the tracker's mapped accounts are absent (missing, not zero)."),
  verification_status = "repository_computed", explanation = "Each panel ranks institutions by one fiscal measure attributed through Atlas programs.",
  interpretation_risks = "Attribution to a single institution understates shared programs; panel order reflects amounts of one measure only, not institutional importance.",
  title = "Federal financial resources by institution, FY2022-FY2025 (by measure)", fact_ids = fx(function(d) grepl("FIG-I04b", d$exhibit_ids)), src_ids = paste(S_FS, S_ATLAS, sep = ";"), script = SCRIPT))
# I05 institutions x sectors by basis
for (g in c(a = "formal_targeting", b = "observed", c = "indirect_potential")) {
  k <- names(which(c(a = "formal_targeting", b = "observed", c = "indirect_potential") == g))
  h <- hb_inst_sector_heat(comp, views[[paste0("coverage_", g, "_institution_sector")]], FAM)
  save_fig(hb_figure(paste0("FIG-I05", k), h$plot, h$data, sprintf("Institutions x sectors: %s", tolower(IA_BASIS_GROUP_LABEL[[g]])),
    "Number of Atlas programs per institution and sector on this coverage basis only",
    question = sprintf("For each sector, how many programs does each institution deliver on the '%s' basis?", IA_BASIS_GROUP_LABEL[[g]]),
    units = "Number of Atlas programs", period = sprintf("As of %s", AS_OF), source_note = ATLAS_SRC_NOTE,
    caveats = c("Coverage bases are shown in separate exhibits (I05a formal/targeting, I05b observed use, I05c indirect/potential) and must not be summed.", "Up to 28 institutions with the most program links are shown.", "Horizontal programs are excluded from sector cells.", VS_NOTE),
    verification_status = "repository_computed", explanation = "Tiles count programs linking an institution (any delivery role) to a sector on one coverage basis.",
    interpretation_risks = "Program counts are not dollars or effectiveness; observed use depends on what award data and announcements were available.",
    chapter = "11", body_h = h$body_h, width = h$width, fact_ids = fx(function(d) grepl(paste0("FIG-I05", k), d$exhibit_ids)), src_ids = S_ATLAS, script = SCRIPT))
}
save_fig(hb_from_ia(ia_chart_stack(comp, AS_OF, FAM), "FIG-I06", "11",
  question = "Which institutions deliver programs mapped to each technology and supply-chain stage across the six priority technologies?",
  units = "Number of Atlas programs", period = sprintf("As of %s", AS_OF), source_note = ATLAS_SRC_NOTE,
  caveats = c("Formal eligibility, explicit targeting, indirect and potential bases are included here; observed use is excluded.", "The 22 institutions with the most program-cell links are shown.", "'All' means a program is not stage-specific.", VS_NOTE),
  verification_status = "repository_computed", explanation = "Each panel is a technology; tiles count programs per institution and stage.",
  interpretation_risks = "This chart mixes the formal, targeting, indirect and potential bases (all non-observed bases); use I05a-c or tables/ch11_tech_stage_institution_grid.csv to separate them.",
  title = "Institutions x tools x supply-chain stages, six priority technologies", fact_ids = character(), src_ids = S_ATLAS, script = SCRIPT))
for (s in names(SECT)) {
  k <- letters[match(s, names(SECT))]
  m <- hb_inst_sector_map(comp, s, SECT[[s]], FAM)
  save_fig(hb_from_ia(m, paste0("FIG-I07", k), "11",
    question = sprintf("Which institutions deliver programs at each supply-chain stage of %s?", tolower(SECT[[s]])),
    units = "Number of Atlas programs", period = sprintf("As of %s", AS_OF), source_note = ATLAS_SRC_NOTE,
    caveats = c("Includes formal eligibility, explicit targeting and observed use (independently sourced); indirect and potential support are excluded.", "Same stage vocabulary as Chapters 3 and 8 (six stages); 'All stages' means the program is not stage-specific.", "Program-level details, instruments, authorities and tracker dollars by measure: tables/ch11_sector_institution_map.csv.", VS_NOTE),
    verification_status = "repository_computed", explanation = sprintf("Tiles count Atlas programs linked to %s at each stage, by institution with a delivery role.", tolower(SECT[[s]])),
    interpretation_risks = "Counts combine formal and observed bases for a compact map; the table separates them. Program counts are not dollars.",
    fact_ids = fx(function(d) grepl(paste0("FIG-I07", k), d$exhibit_ids)), src_ids = S_ATLAS, script = SCRIPT))
}
g8 <- hb_layer_glyphs(ly, comp, FAM)
save_fig(hb_figure("FIG-I08", g8$plot, g8$data, "Congressional jurisdictions by policy function",
  "Committees (subcommittees rolled up) x policy function of the authorities involved; one square per jurisdiction layer present",
  question = "Which House, Senate and joint committees hold formal, inferred, appropriations, oversight or actual legislative roles over each policy function?",
  units = "Presence of a layer (categorical); counts of authorities in figure data", period = "119th Congress (rules as of 2025-01-03; bill activity to 2026-12-13)",
  source_note = sprintf("Rules of the House, 119th Congress, Rule X (rules.house.gov) and Standing Rules of the Senate, Rule XXV (S. Doc. 117-9); GovInfo BILLSTATUS XML; appropriations subcommittee jurisdictions; compiled in %s (crosswalks/authority_committee.csv, committee_institution.csv, legislation_committee.csv; outputs/institutional_atlas/tables/v02_congress_function_layers.csv).", ATLAS_NOTE),
  caveats = c("Layers are distinct evidence types and are never merged: formal jurisdiction (rule text or interpretation), inferred, appropriations, oversight and actual legislative activity.", "Subcommittees are rolled up to their full committee for display (codes absent from the registry by system-code prefix); tables/ch12_jurisdiction_layers_by_function.csv keeps them. House Judiciary (hsju00) is referenced in the jurisdiction crosswalks but has no Atlas committee record.", "119th Congress baseline; the 120th Congress convenes 2027-01-03.", VS_NOTE),
  verification_status = "repository_computed", explanation = "Each square marks that a committee holds that type of relationship to at least one authority in the policy function.",
  interpretation_risks = "Presence of a layer does not measure the weight of a committee's role; inferred links are analyst mappings awaiting congressional review.",
  denominator = "None", chapter = "12", body_h = g8$body_h, width = g8$width, fact_ids = fx(function(d) grepl("FIG-I08", d$exhibit_ids)),
  src_ids = paste(src_id(c("house_rule_x_119", "senate_rule_xxv")), S_BS, S_ATLAS, sep = ";"), script = SCRIPT))
save_fig(hb_from_ia(ia_chart_committee(comp, views, "sector", AS_OF, FAM), "FIG-I09", "12",
  question = "How many sector-relevant programs fall under each committee's jurisdiction, by sector?",
  units = "Number of Atlas programs", period = "119th Congress",
  source_note = sprintf("House Rule X and Senate Rule XXV (119th Congress) committee jurisdictions mapped to Atlas authorities and programs; %s (outputs/institutional_atlas/tables/view_committee_x_sector.csv).", ATLAS_NOTE),
  caveats = c("Jurisdiction bases included: formal rule, rule interpretation and inferred (inferred links are flagged for congressional review).", "Sector links use formal eligibility and explicit targeting only.", "By-layer sector counts: tables/ch12_jurisdiction_layers_by_sector.csv.", VS_NOTE),
  verification_status = "repository_computed", explanation = "Tiles count programs whose authorities fall under a committee's jurisdiction and that are eligible for or target the sector.",
  interpretation_risks = "Formal and inferred jurisdiction are combined in this chart; use the by-layer table to separate them.",
  fact_ids = fx(function(d) grepl("FIG-I09", d$exhibit_ids)), src_ids = paste(src_id(c("house_rule_x_119", "senate_rule_xxv")), S_ATLAS, sep = ";"), script = SCRIPT))
h11 <- hb_audit_heat(au, comp, FAM)
save_fig(hb_figure("FIG-I11", h11$plot, h11$data, "Documented implementation and delivery findings by institution",
  "Distinct GAO, inspector-general and TIGTA audit findings linked to each institution, by implementation theme",
  question = "Which institutions and implementation themes are covered by audit findings recorded in the Atlas and Evidence Base?",
  units = "Number of distinct audit findings", period = "Audit reports 2005-2026 (as ingested)",
  source_note = sprintf("GAO, DOE OIG, Commerce OIG and TIGTA reports (citations in tables/ch10_documented_delivery_outcomes.csv and the evidence fragment); findings extracted in the NEIS Industrial Policy Evidence Base (data/evidence_base/studies) and linked to institutions in %s (crosswalks/institution_evidence.csv, evidence_class = descriptive_audit).", ATLAS_NOTE),
  caveats = c("Counts reflect the audits ingested so far, not all audits; they are not a performance measure.", "Audit findings are descriptive, not causal estimates.", "Most findings are draft extractions; see each EVID row's status."),
  verification_status = "ai_extracted", explanation = "Tiles count distinct audit findings linked to an institution under each theme; the findings themselves are listed in the Chapter 10 table.",
  interpretation_risks = "More findings may reflect more audit attention (for example on large new programs), not worse delivery.",
  denominator = "None", chapter = "10", body_h = h11$body_h, width = h11$width, fact_ids = fx(function(d) grepl("FIG-I11", d$exhibit_ids)),
  src_ids = paste(c(S_EB, S_ATLAS, src_id(paste0("eb:", unique(au$study_id)))), collapse = ";"), script = SCRIPT))
h12 <- hb_intl_heat(ARR, FOCUS, FAM)
save_fig(hb_figure("FIG-I12a", h12$plot, h12$data, "International arrangements with US institutions, by partner and function",
  "Number of Atlas international arrangements naming each partner economy, by international function",
  question = "Through which kinds of international arrangements (critical-minerals agreements, development and export finance, trusted sourcing, screening, trade) do US institutions engage Japan, Korea, the EU, the UK and other partners?",
  units = "Number of arrangements", period = sprintf("Arrangements signed 2018-2026, status as of %s", AS_OF),
  source_note = sprintf("Agreement texts, joint statements and agency releases cited per arrangement (tables/ch13_international_arrangements.csv, prov_source_ids); compiled in %s (data/institutional_atlas/international_arrangements.yml).", ATLAS_NOTE),
  caveats = c("An arrangement with several functions or partners counts once in each cell.", sprintf("%d of %d arrangement records are AI-extracted only.", sum(ARR$verification_status == "ai_extracted"), nrow(ARR)), "Status ranges from announced to in force; some are dormant or unknown."),
  verification_status = "repository_computed", explanation = "Tiles count arrangements naming the partner and recording the function.",
  interpretation_risks = "Counts of arrangements do not measure their depth, funding or implementation.",
  denominator = "None", chapter = "13", body_h = h12$body_h, width = h12$width, fact_ids = fx(function(d) grepl("FIG-I12a", d$exhibit_ids)), src_ids = S_ATLAS, script = SCRIPT))
iown <- ips_own[ips_own$owner != "owner not recorded", ]
iown$country <- CNAME[iown$country]
h12b <- hb_country_owner_plot(iown, FAM)
save_fig(hb_figure("FIG-I12b", h12b$plot, h12b$data, "Which national institutions own clean-industry programmes in partner economies",
  "Programme records in the NEIS country policy sets naming each institution as owner (top six per country)",
  question = "Which ministries, agencies and public finance institutions own the clean-industry programmes recorded for Japan, Korea, the UK, Germany, France, Italy, Canada and Australia?",
  units = "Number of programme records", period = "Records compiled 2026-11 to 2026-12",
  source_note = "National budgets, statutes and agency programme pages cited per record; GTA New Industrial Policy Observatory and IEA Policies and Measures entries folded in; compiled in the NEIS IPS country policy sets (data/reference/industrial_policy/<iso3>/records.yml, methodology 0.9.0, reviewed sets #384/#404). Only programme names, owners and instrument types are used; no IPS scores.",
  caveats = c("A record naming several owners counts once for each.", "Record counts reflect the scope of each NEIS country set (11 technologies x six stages), not national programme counts.", "Owner strings are as recorded (abbreviations such as METI, MOTIE, KEXIM). Germany, France and Italy sets include EU-level records owned by the European Commission or EU member states generally."),
  verification_status = "repository_computed", explanation = "Bars count programme records per owning institution, faceted by country.",
  interpretation_risks = "A ministry with many small records may appear larger than a finance institution with a few large programmes.",
  denominator = "None", chapter = "13", body_h = h12b$body_h, width = h12b$width, fact_ids = fx(function(d) grepl("FIG-I12b", d$exhibit_ids)), src_ids = S_IPS, script = SCRIPT))

# =====================================================================================================================
# Profiles (institutions)
# =====================================================================================================================
cat("Profiles ...\n")
FD <- facts_df()
for (id in PROFILE_IDS) {
  body <- ia_institution_profile(id, comp, views, fiscal, ev$findings, v02$financial_positions)
  if (is.null(body)) next
  body <- sub("^# [^\n]*\n", "", body)
  pf <- FD[grepl(paste0("(^|; )", id, "($|;)"), FD$record_id) | grepl(paste0(" ", id, " "), FD$record_id), ]
  aud <- au[au$institution_id == id, c("evid_id", "theme", "study_id", "principal_result")]
  md <- c(sprintf("# %s (%s)", iname(id), ilab(id)),
          sprintf("_Snapshot %s | producer %s | Atlas id `%s` | Atlas records as of %s | status: %s_", SNAP, OWNER, id, AS_OF,
                  gsub("_", " ", I$verification_status[I$institution_id == id])), "",
          "Factual profile for the Handbook research pack. It contains no assessment of performance or adequacy. Fiscal measures are reported separately and never added.", "",
          "## Handbook facts for this institution", "", hb_fact_table(pf), "",
          if (nrow(aud)) c("## Documented audit findings (descriptive, not causal)", "", hb_md_table(transform(aud, principal_result = hb_inst_sentence(principal_result, 300)),
                                                                                                    c("evid_id", "theme", "study_id", "principal_result"), c("EVID", "Theme", "Evidence Base study", "Finding")), "") else NULL,
          "## Atlas profile (regenerated from the Atlas v0.2 records)", "", gsub("\n## ", "\n### ", paste0("\n", body)))
  writeLines(md, file.path(P$profiles, "institutions", paste0(id, ".md")), useBytes = TRUE)
}

# =====================================================================================================================
# Chapter briefs
# =====================================================================================================================
cat("Chapter briefs ...\n")
FD <- facts_df(); EV <- do.call(rbind, EVIDS)
ex_rows <- function(ids) { d <- do.call(rbind, lapply(FIGS[ids], function(s) data.frame(id = s$id, file = if (s$status == "unavailable") "(metadata only)" else sprintf("figures/institutions/%s.png", s$id),
                                                                                         q = s$question, st = s$status, stringsAsFactors = FALSE)))
  hb_md_table(d, c("id", "file", "q", "st"), c("FIG id", "File", "Question answered", "Status")) }
tab_rows <- function(t) hb_md_table(t, c("f", "cols", "src"), c("Table", "Columns", "Source"))
header <- function(n, title, status) c(sprintf("# Chapter %d. %s", n, title), sprintf("_Snapshot %s · producer %s · status: %s_", SNAP, OWNER, status), "")
COMMON_CAV <- c(sprintf("- All Atlas records are AI-extracted or AI source-checked (as of %s); none is researcher-verified. Repository counts are `repository_computed`, and the status of the underlying records still applies.", AS_OF),
                "- Fiscal measures are reported separately (authorization, appropriation, obligation, outlay, tax expenditure, loan principal, credit subsidy) and never added.",
                "- Missing values are shown as n/a and are not zero.")
fsel <- function(ch, pat = NULL) { d <- FD[FD$chapter == ch, ]; if (!is.null(pat)) d <- d[grepl(pat, d$record_id) | grepl(pat, d$statement), ]; d }

# ---- Chapter 10
f10 <- FD[FD$chapter == "10", ]
f10_core <- f10[!grepl("statutory mandate:|operational status at|staffing:|FY2026 .* amount of|The NEIS spending tracker attributes", f10$statement) | f10$record_id %in% PF_IDS, ]
f10_core <- f10_core[!grepl("financial_position\\[", f10_core$record_id), ]
pf_short <- pf_tab[c("acronym", "operational_status", "authorities", "authority_expiry", "instruments", "statutory_ceiling", "remaining_authority",
                     "outstanding_commitments", "staffing_fte", "international_functions")]
au_s <- uf[c("evid_id", "theme", "study_id", "principal_result")]; au_s$principal_result <- hb_inst_sentence(au_s$principal_result, 260)
au_s$institutions <- vapply(uf$evidence_ref, function(r) paste(unique(ilab(au$institution_id[au$evidence_ref == r])), collapse = ", "), "")
ch10 <- c(header(10, "The US institutional landscape", "ready for drafting"),
  "## Chapter scope",
  "Which federal institutions make, finance, deliver, regulate and oversee US industrial policy for the electro-industrial economy; what statutory mandates and authorities they hold; which instruments they administer; what financial resources and authorities they have; their operational status after the 2025-26 reorganisations; staffing, reporting and international responsibilities where recorded; and documented implementation findings from audits.",
  "",
  "Definitions. *Institution*: a federal department, sub-agency office, independent agency, government corporation or legislative-branch agency recorded in the Institutional Atlas v0.2 (`data/institutional_atlas/institutions.yml`). *Authority*: a statutory or executive legal basis (`authorities.yml`), recorded only from statute, regulation or executive instruments. *Financial position measures* (never additive): statutory ceiling (cap on principal or exposure), remaining authority (headroom under a cap), outstanding commitments (exposure or unpaid obligations), historical deployment (obligations or authorizations to date), annual appropriation, available funding (unobligated balance), credit subsidy available, and budget request (not enacted). Loan principal and guarantees are exposure, not spending; only credit subsidy is budget cost.",
  "", "## Key facts", "", hb_fact_table(f10_core), "",
  sprintf("Financial-position facts for each public finance institution (%d facts, %s to %s) are in `tables/ch10_public_finance_positions.csv` with their fact ids; mandate, status, staffing and FY2026 budget-line facts per institution are in the institution profiles (`profiles/institutions/`).",
          sum(!is.na(fp$fact_id)), min(fp$fact_id), max(fp$fact_id)), "",
  "### Comparative profile of public finance institutions", "",
  "Full side-by-side (mandate, authorities and expiry, programs, instruments, eligibility, financial authorities, every financial-position measure, tracker dollars by measure, staffing, reporting requirements, international roles, committees, sources): `tables/ch10_public_finance_institutions.csv`. Summary:", "",
  hb_md_table(pf_short, names(pf_short), c("Institution", "Status", "Authorities [legal status]", "Authority expiry", "Instruments", "Statutory ceiling", "Remaining authority", "Outstanding commitments", "FTE", "International functions")), "",
  "## Empirical research", "",
  sprintf("Documented implementation and delivery findings (exhibit I11): %d distinct GAO, inspector-general and TIGTA findings from %d reports, registered as `audit_finding` evidence (%s to %s). All are descriptive; none is a causal estimate, and they are not a complete audit census. Full text, citation and URL per finding: `tables/ch10_documented_delivery_outcomes.csv` and the evidence fragment. Broader evidence on institutional design (Chapter 9) is produced by the `evidence` owner.",
          nrow(uf), length(unique(uf$study_id)), min(uf$evid_id), max(uf$evid_id)), "",
  hb_md_table(au_s, c("evid_id", "institutions", "theme", "study_id", "principal_result"), c("EVID", "Institution(s)", "Theme", "Evidence Base study", "Finding (abridged)")), "",
  "## Exhibits", "", ex_rows(c("FIG-I01", "FIG-I02", "FIG-I03", "FIG-I04", "FIG-I04b", "FIG-I11")), "",
  "Tables:", "",
  tab_rows(data.frame(f = c("tables/ch10_public_finance_institutions.csv", "tables/ch10_public_finance_positions.csv", "tables/ch10_institutions.csv", "tables/ch10_authorities.csv", "tables/ch10_documented_delivery_outcomes.csv"),
    cols = c("One row per public finance institution (DOE EDF/LPO, DPA Title III, EXIM, DFC, OSC, CHIPS, USDA RUS, FFB): mandate, authorities, expiry, programs, instruments, eligibility, financial authorities, one column per financial-position measure, tracker obligations / loan principal / tax expenditure FY2022-25 (separate columns), staffing, reporting, international roles, committees, status, sources",
             "One row per financial-position record: fact_id, institution, measure, program or authority, amount_usd, as_of, period, basis, source_id, location, note",
             "All 82 institution records: mandate, functional group, status, decision authority, staffing, reporting, international functions, verification",
             "All 86 authorities: citation, enacting law, legal status, expiration, authorization limits, permitted instruments, implementing institutions, verification",
             "Audit findings x institution: evid_id, theme, Evidence Base finding and study ids, publisher, year, title, URL, finding text, extraction status"),
    src = c("Atlas v0.2 institutions.yml, authorities.yml, crosswalks; v02_financial_positions; NEIS spending tracker", "Atlas v0.2 financial_position records (budget appendices, agency reports, statutes)", "Atlas v0.2 institutions.yml", "Atlas v0.2 authorities.yml", "Atlas institution_evidence.csv x Evidence Base studies"), stringsAsFactors = FALSE)), "",
  "Profiles: `profiles/institutions/<institution_id>.md` for ", paste(sprintf("`%s`", PROFILE_IDS), collapse = ", "), ".", "",
  "## Relevant patterns", "",
  sprintf("- %d of %d institution records (%s) carry a 2025-26 restructuring (renaming, merger or relocation), and %d are recorded as terminated; DOE alone accounts for several (the Loan Programs Office became the Office of Energy Dominance Financing on 2025-11-20; the Grid Deployment Office is no longer on the organization chart).", st[["active_restructured"]], nrow(I), sprintf("%.0f%%", 100 * st[["active_restructured"]] / nrow(I)), st[["terminated"]]),
  "- Public finance authority is concentrated in a few credit institutions whose headroom under statutory caps is recorded as much larger than their outstanding exposure (DOE Title 17 remaining authority $128.5bn vs $18.2bn outstanding; EXIM $100.2bn headroom under a $135bn cap; DFC $162.9bn remaining under a $205bn cap), while annual credit-subsidy appropriations are in the tens to hundreds of millions of dollars.",
  "- Several key authorities have dated end points within or near the Handbook period: EXIM charter 2026-12-31; DPA Title III sunset 2026-12-11, extended to 2027-09-30 by H.R. 1520 (signed per White House, public law number pending); EPAct sec. 1706 commitment authority 2028-09-30; OSC new-lending authority 2028-10-01; BUILD Act (DFC) 2031-12-31.",
  sprintf("- Staffing is recorded for few institutions (%d of %d), mostly from OMB budget appendix FTE lines; EDF/LPO direct FTE was 243 in FY2025 with FY2026 estimates of 105.", sum(!vapply(raw_inst, function(r) is.null(r[["staffing"]]), TRUE)), length(raw_inst)),
  "", "## Caveats and outstanding questions", "", COMMON_CAV,
  "- DPA Title III: the extension to 2027-09-30 rests on a White House statement of signature (2026-12-12); the public law number and enrolled text were not available by 2026-12-14 (status `signed_awaiting_public_law`).",
  "- EXIM: no enacted reauthorization was found by 2026-12-14; status after 2026-12-31 is open. Arrangements that rely on EXIM finance (for example the February 2026 critical-minerals frameworks) inherit this uncertainty.",
  "- DOE EDF: no official total of remaining loan authority by section was found from a primary source; the $128.5bn figure is the OMB appendix FFB direct-loan limitation line. The Transmission Facilitation Program is listed under EDF on one DOE page and under OE on another (recorded as a conflict).",
  "- USDA RUS reorganisation (2026-06 announcement, court-ordered pause reported) has unknown current status.",
  "- Staffing and reporting requirements are recorded for a minority of institutions; DPA Title III has neither.",
  "- Tracker attribution (I04b) counts each program under one institution; shared programs are understated for co-delivering institutions.")
writeLines(ch10, file.path(P$chapters, "10_institutional_landscape.md"), useBytes = TRUE)

# ---- Chapter 11
f11 <- FD[FD$chapter == "11", ]
gsum <- stats::aggregate(n_programs ~ tech + basis_group, data = grid_tab[grid_tab$stage != "All" & grid_tab$tech %in% HB_PRIORITY_TECH, ], FUN = sum)
ch11 <- c(header(11, "Institutions x Tools x Sectors", "ready for drafting"),
  "## Chapter scope",
  "For each priority sector (critical minerals, batteries, electric vehicles, grid equipment, nuclear, solar, wind), which institutions deliver programs at which supply-chain stage; which named programs and instruments they use; under which statutory authorities; on which coverage basis (formal eligibility and explicit targeting, observed awards and activity, indirect or potential support); with which tracker resources by fiscal measure; and through which international arrangements.",
  "",
  "Definitions. Stages and technologies follow the AIB Explorer vocabulary used in Chapters 3 and 8 (six stages: Extraction, Refining & Processing, Component Manufacturing, Assembly, Deployment & Use, Recovery; critical minerals = Extraction and Refining plus the Atlas critical-minerals sector). Coverage bases (Atlas v0.2) are kept separate: *formal eligibility* (statute, regulation or solicitation makes the cell eligible), *explicit targeting* (the cell is named as a target), *observed use* (documented awards, loans or obligations), *indirect enabling* (support for an input the cell depends on) and *potential applicability* (broadly available program that could apply). Atlas mappings are independently sourced; inherited IPS mappings are kept for comparison only (`tables/ch11_atlas_vs_ips_mapping_comparison.csv`).",
  "", "## Key facts", "", hb_fact_table(f11), "",
  "## Empirical research", "", "No new empirical findings are introduced in this chapter. Implementation evidence by institution is in Chapter 10 (I11) and in the sector profiles of the Atlas (`outputs/institutional_atlas/sector_profiles/`).", "",
  "## Exhibits", "", ex_rows(c("FIG-I05a", "FIG-I05b", "FIG-I05c", "FIG-I06", sprintf("FIG-I07%s", letters[seq_along(SECT)]))), "",
  "Tables:", "",
  tab_rows(data.frame(f = c("tables/ch11_sector_institution_map.csv", "tables/ch11_tech_stage_institution_grid.csv", "tables/ch11_sector_international_arrangements.csv", "tables/ch11_coverage_v01_v02.csv", "tables/ch11_atlas_vs_ips_mapping_comparison.csv"),
    cols = c("sector, tech, stage, basis, basis_group, program_id, program_name, implementation_status, delivery_institutions (with role), instruments, authorities, tracker obligations / loan principal / tax expenditure FY2022-25 (program totals, separate columns), verification_status, source_id",
             "tech (11, HB order) x stage (six + 'All') x basis_group: n_programs, n_institutions, program and institution lists. Rows line up with the Chapter 3 and Chapter 8 technology x stage grids",
             "sector x arrangement: id, name, type, partners, US institutions, status, signed date, verification",
             "Atlas v0.1 vs v0.2 coverage counts by basis", "Atlas cell mappings vs inherited IPS cell mappings (comparison only; no scores)"),
    src = c("Atlas v0.2 program_sector_node, institution_program_role, program_instrument, program_authority; NEIS spending tracker", "Atlas v0.2 program_sector_node x institution_program_role", "Atlas v0.2 international_arrangements.yml", "Atlas v0.2 baselines", "Atlas v0.2 v02_ips_comparison"), stringsAsFactors = FALSE)), "",
  "## Relevant patterns", "",
  paste0("- Programs by technology and coverage basis, summed over the six stages (program-stage links, priority technologies): ",
         paste(vapply(HB_PRIORITY_TECH, function(t) sprintf("%s formal/targeting %s, observed %s, indirect/potential %s", HB_TECH_SHORT[[t]],
                                                            sum(gsum$n_programs[gsum$tech == t & gsum$basis_group == "formal_targeting"]),
                                                            sum(gsum$n_programs[gsum$tech == t & gsum$basis_group == "observed"]),
                                                            sum(gsum$n_programs[gsum$tech == t & gsum$basis_group == "indirect_potential"])), ""), collapse = "; "), "."),
  paste0("- Institutions with a delivery role in the most programs per sector (formal, targeting or observed; program counts): ",
         paste(vapply(names(SECT), function(s) { dl <- hb_inst_sector_cells(comp, s, c(IA_BASIS_GROUPS$formal_targeting, IA_BASIS_GROUPS$observed))
           tp <- utils::head(sort(tapply(dl$program_id, dl$actor_id, function(x) length(unique(x))), decreasing = TRUE), 4)
           sprintf("%s: %s", SECT[[s]], paste(sprintf("%s %d", ilab(names(tp)), as.integer(tp)), collapse = ", ")) }, ""), collapse = "; "),
         ". Treasury/IRS and the Office of Tax Policy (tax credits) and CBP (trade and forced-labour enforcement) recur across sectors because tax and border measures are mapped to many cells."),
  "- DPA Title III's materials program (US-DPA-T3-MATERIALS) is mapped in the Atlas to the batteries and EV sectors at the Extraction stage (rows carry an explicit sector id), so it appears in those maps rather than in the critical-minerals map; DFC enters the critical-minerals map through one program (US-DFC-FINANCE, observed use, not stage-specific).",
  "- Observed-use coverage is narrower than formal eligibility in every sector: many programs make a cell eligible without documented awards in it at the as-of date.",
  "", "## Caveats and outstanding questions", "", COMMON_CAV,
  "- Tracker dollars in the sector table are program totals across all sectors a program serves; they are not sector-attributed and must not be summed across sectors or stages.",
  "- Observed use depends on available award data and announcements; absence of observed use is missing evidence, not zero activity.",
  "- Solar and wind are mapped as separate Atlas sectors here (the Atlas sector profile combines them as `solar_wind`).",
  "- I06 combines the non-observed bases for a compact view; use I05a-c and the grid table to keep bases apart.",
  "- The critical-minerals map counts only Atlas rows tagged to the critical-minerals sector or to its technology cells without another explicit sector id; mineral-stage rows tagged to batteries, EVs or wind (for example DPA Title III materials and DoD rare-earth magnet programs) appear in those sector maps instead. Use tables/ch11_tech_stage_institution_grid.csv (Extraction and Refining rows) for a technology-stage view of minerals.",
  "- Program-level tracker totals include some programs whose account mapping looks broad (for example US-RURAL-TRIBAL-ENERGY-FINANCE, $13.2bn obligations FY2022-25 via account 012-1230, a USDA rural electrification account); verify the account attribution before citing.")
writeLines(ch11, file.path(P$chapters, "11_integrated_sector_maps.md"), useBytes = TRUE)

# ---- Chapter 12
f12 <- FD[FD$chapter == "12", ]
ch12 <- c(header(12, "Congressional jurisdictions", "ready for drafting"),
  "## Chapter scope",
  "Which House, Senate and joint committees have formal jurisdiction over the authorities, institutions and programs of US industrial policy; how authorizing and appropriations responsibilities divide; which committees actually handled the relevant bills; which oversight relationships are recorded; and how jurisdiction maps onto the priority sectors. The baseline is the 119th Congress (2025-01-03 to 2027-01-03), with a list of records to update for the 120th Congress.",
  "",
  "Definitions (kept separate throughout): *formal jurisdiction* = committee subject named in House Rule X cl. 1 or Senate Rule XXV para. 1 (`formal_rule`); *rule interpretation* = a subject within a rule clause by established reading (`rule_interpretation`); *inferred* = analyst mapping by subject matter where the rule does not name the authority or institution (`inferred`, flagged for congressional review); *actual referrals and activity* = GovInfo BILLSTATUS committee actions (referred to, markup, reported, discharged); *appropriations* = the House and Senate appropriations subcommittee that funds the program's budget account; *oversight* = committee-institution oversight relationship.",
  "", "## Key facts", "", hb_fact_table(f12), "",
  "## Empirical research", "", "No empirical findings are introduced in this chapter.", "",
  "## Exhibits", "", ex_rows(c("FIG-I08", "FIG-I09")), "",
  "Tables:", "",
  tab_rows(data.frame(f = c("tables/ch12_committees.csv", "tables/ch12_authority_committee_jurisdiction.csv", "tables/ch12_committee_institution.csv", "tables/ch12_bill_committee_activity.csv",
                            "tables/ch12_appropriations_subcommittee_programs.csv", "tables/ch12_jurisdiction_layers_by_function.csv", "tables/ch12_jurisdiction_layers_by_sector.csv", "tables/ch12_records_to_update_120th.csv"),
    cols = c("All 91 committee records: chamber, name, kind, parent, formal jurisdiction text, rule citation, policy functions, verification",
             "authority x committee: jurisdiction_basis (formal_rule, rule_interpretation, inferred, appropriations_allocation, reported_or_markup), rule citation, source, limitations",
             "committee x institution: relationship (authorizing, oversight, appropriations), rule citation, limitations (inferred flagged)",
             "bill x committee activity from BILLSTATUS: activity, date, bill status, public law",
             "appropriations subcommittee x program via budget accounts", "committee x policy function x layer: n_authorities, authority ids",
             "committee x sector x layer: n_programs, program ids", "record_type, record_id, reason for re-verification at the 120th Congress"),
    src = c("Atlas committees.yml (House Rule X, Senate Rule XXV, Congress.gov API)", "Atlas crosswalks/authority_committee.csv", "Atlas crosswalks/committee_institution.csv", "GovInfo BILLSTATUS via Atlas sources/congress",
            "Atlas appropriations_accounts.yml", "Atlas v02_congress_function_layers", "Atlas v02_congress_sector_layers", "Atlas registries; docs/institutional_atlas/CONGRESS_120_UPDATE.md"), stringsAsFactors = FALSE)), "",
  "Committee profiles from the Atlas: `outputs/institutional_atlas/congressional_profiles/<committee_id>.md`.", "",
  "## Relevant patterns", "",
  "- Credit and finance authorities split across banking/financial-services committees (EXIM, DPA), foreign affairs committees (DFC), armed services committees (OSC, DPA Title III purchases) and energy committees (DOE loan authorities), with appropriations spread across several subcommittees (Energy-Water, Defense, State-Foreign Operations, Agriculture).",
  "- Tax incentives sit with Ways and Means and Finance; the reconciliation act P.L. 119-21 (H.R. 1) was reported as an original measure by the House Budget Committee after committee markups.",
  "- Several bills of interest were pending at the snapshot (FY2027 NDAA versions, EXIM and DPA reauthorization bills, critical-minerals investment bills); bills not enacted by 2027-01-03 die at sine die.",
  "", "## Caveats and outstanding questions", "", COMMON_CAV,
  "- Inferred links are analyst mappings; they need congressional review before publication as jurisdiction.",
  "- The House rules amendments adopted during the 119th Congress were not checked (known gap in CONGRESS_120_UPDATE.md); Senate Rule XXV text is from S. Doc. 117-9 and S. Res. 445 (108th) changes are not written into it.",
  "- BILLSTATUS covers a curated list of bills of interest (config/institutional_atlas/bills.csv), not all legislation touching the sectors.",
  "- The 120th Congress convenes 2027-01-03: committee rosters, subcommittee codes and jurisdictions must be re-verified; 119th records are preserved and 120th records added next to them.")
writeLines(ch12, file.path(P$chapters, "12_congressional_jurisdictions.md"), useBytes = TRUE)

# ---- Chapter 13
f13 <- FD[FD$chapter == "13", ]
ev13 <- EV[EV$chapter == "13", ]
ch13 <- c(header(13, "International institutional arrangements", "partial"),
  "## Chapter scope",
  "What institutions and coordination mechanisms partner economies (Japan, Korea, the EU, the UK, Germany, France, Italy, Canada, Australia and others) use for clean-industry policy: which ministries, agencies and public finance institutions own programmes; which bilateral and plurilateral arrangements link them to US institutions; and which implementation outcomes are documented in the Evidence Base. No institutional model is recommended for the United States.",
  "",
  "Definitions. *Arrangement*: an international agreement, framework, MOU or partnership involving a US institution (Atlas `international_arrangements.yml`); types are bilateral, plurilateral, multilateral and institutional MOU. *Programme record*: a national programme in the NEIS country policy sets (`data/reference/industrial_policy/<iso3>/records.yml`); only names, owners, instrument types and status are used, never IPS scores. *Institutional case*: an Evidence Base synthesis of how an arrangement was organised and what its studies document (`data/evidence_base/curated/institutional_cases.yml`).",
  "", "## Key facts", "", hb_fact_table(f13), "",
  "## Empirical research", "",
  sprintf("%d Evidence Base institutional cases outside the United States are registered as evidence (%s to %s). Each is an AI-drafted synthesis of linked findings; the evidence type is as recorded in the case file, and the case file's US-transferability field is deliberately not reproduced. Full governance, coordination, capacity and accountability fields: `tables/ch13_institutional_cases_international.csv`.",
          nrow(ev13), min(ev13$evid_id), max(ev13$evid_id)), "",
  hb_md_table(transform(ev13, finding = hb_inst_sentence(finding, 380)), c("evid_id", "country", "intervention", "evidence_type", "finding", "location"),
              c("EVID", "Country", "Arrangement", "Evidence type", "Documented outcomes (abridged)", "Location")), "",
  "Narrative context for authors: `docs/evidence_base/INSTITUTIONAL_EVIDENCE_REVIEW.md` sections 2 (cases at a glance), 3 (administrative capacity by instrument), 4 (capture versus passive inefficiency), 5 (credible commitment), 8 (contradictions) and 9 (gaps). Sections 7 and 12.4 of that document contain US institutional options; they are prescriptive and out of scope for the Handbook.", "",
  "## Exhibits", "", ex_rows(c("FIG-I12a", "FIG-I12b")), "",
  "Tables:", "",
  tab_rows(data.frame(f = c("tables/ch13_international_arrangements.csv", "tables/ch13_country_programme_records.csv", "tables/ch13_institutional_cases_international.csv"),
    cols = c("All 44 arrangements: type, partners, international functions, US institutions, foreign counterparts, authorities, legal form, status, signed date, sectors, description, status note, verification, sources",
             "Programme records for JPN, KOR, GBR, DEU, FRA, ITA, CAN, AUS: policy id and name, owner, instrument archetype, status, announcement date, source database and URL, record status (no scores)",
             "Non-US institutional cases: arrangement, governance, implementing agencies, decision authority, coordination, capacity, accountability, documented outcomes, evidence type, source finding and study ids"),
    src = c("Atlas v0.2 international_arrangements.yml", "NEIS IPS country sets (methodology 0.9.0)", "Evidence Base curated institutional_cases.yml"), stringsAsFactors = FALSE)), "",
  "## Relevant patterns", "",
  "- Japan is the partner named in the most Atlas arrangements, followed by India, the EU, Korea and Australia; critical-minerals agreements and trusted-sourcing arrangements are the most frequent functions.",
  sprintf("- In the country sets, the owner named most often is a line ministry in most countries (%s). Owners of the loan, guarantee, equity and export-finance records are: %s.",
          paste(vapply(unique(ips_own$country), function(cc) { o <- sort(table(ips_own$owner[ips_own$country == cc & ips_own$owner != "owner not recorded"]), decreasing = TRUE); sprintf("%s: %s", cc, names(o)[1]) }, ""), collapse = "; "),
          paste(vapply(unique(ips$country), function(cc) { o <- unique(ips_own$owner[ips_own$country == cc & ips_own$policy_id %in% ips$policy_id[ips$instrument_archetype %in% FIN_ARCH]]); sprintf("%s: %s", cc, if (length(o)) paste(o, collapse = ", ") else "none recorded") }, ""), collapse = "; ")),
  "", "## Caveats and outstanding questions", "", COMMON_CAV,
  "- Coverage is partial: the Atlas arrangement list is a curated set (25 of 44 records AI-extracted only); national strategy processes, budgeting procedures and government-industry coordination bodies are covered only where a programme record or Evidence Base case names them.",
  "- Country programme records are drafts reviewed for the IPS pilot (#384/#404); owner strings are not harmonised across countries.",
  "- The status of US financing under several arrangements after 2025 (for example the Lobito Corridor) was not verified; EXIM-financed commitments depend on the EXIM charter after 2026-12-31.",
  "- Partnership-memo country research (docs/partnership_memos.md) was not drawn on in this pass.")
writeLines(ch13, file.path(P$chapters, "13_international_institutions.md"), useBytes = TRUE)

# =====================================================================================================================
# Registry fragments
# =====================================================================================================================
SRC_DF <- mk_src()
hb_write_fragment(FD, "facts", OWNER, P)
hb_write_fragment(EV, "evidence", OWNER, P)
hb_write_fragment(SRC_DF, "sources", OWNER, P)
cat(sprintf("Done: %d facts, %d evidence rows, %d sources, %d figures, %d profiles.\n", nrow(FD), nrow(EV), nrow(SRC_DF), length(FIGS), length(PROFILE_IDS)))
