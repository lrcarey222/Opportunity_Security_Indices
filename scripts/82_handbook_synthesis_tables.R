# Synthesis (owner 'synthesis'): Chapter 14 tables and FACT-7xxx fragment.
# Run from the repo root: Rscript scripts/82_handbook_synthesis_tables.R (after 75-78 and 81; then 79).
source(file.path("scripts", "utils", "handbook_io.R"))
root <- normalizePath(getwd(), winslash = "/")
P <- hb_paths(root)
source(file.path(root, "R", "handbook", "hb_style.R"))

files <- sort(list.files(file.path(root, "data", "evidence_base", "studies"), pattern = "\\.yml$", full.names = TRUE))
st <- do.call(rbind, lapply(files, function(f) {
  s <- yaml::read_yaml(f, handlers = list(int = as.numeric))[["study"]]
  data.frame(study_id = s[["study_id"]], publication_status = as.character(s[["publication_status"]] %||% NA),
             publisher_raw = as.character(s[["journal_or_publisher"]] %||% NA), stringsAsFactors = FALSE)
}))


grp <- function(p, status) {
  rules <- list(
    c("SSRN|arXiv|OSF Preprints|APSA Preprints|EPRI preprint", "Preprint servers (SSRN, arXiv, OSF, APSA, EPRI)", "preprint"),
    c("Government Accountability Office", "U.S. Government Accountability Office (GAO)", "US federal audit/oversight"),
    c("Department of Energy Office of Inspector General", "U.S. DOE Office of Inspector General", "US federal audit/oversight"),
    c("Treasury Inspector General", "Treasury Inspector General for Tax Administration", "US federal audit/oversight"),
    c("Department of Commerce Office of Inspector General", "U.S. Commerce Office of Inspector General", "US federal audit/oversight"),
    c("Congressional Research Service", "Congressional Research Service (CRS)", "US congressional support agency"),
    c("Congressional Budget Office", "Congressional Budget Office (CBO)", "US congressional support agency"),
    c("Joint Committee on Taxation", "Joint Committee on Taxation (JCT)", "US congressional support agency"),
    c("Federal Reserve", "Federal Reserve System (Board and Reserve Banks)", "central bank research"),
    c("Lawrence Berkeley|Idaho National Laboratory", "DOE national laboratories (LBNL, INL)", "US federal research laboratory"),
    c("Council of Economic Advisers|Department of the Treasury|Internal Revenue Service|Bureau of Industry and Security",
      "US executive agencies (CEA, Treasury, IRS, Commerce BIS)", "US executive agency"),
    c("European Court of Auditors", "European Court of Auditors", "non-US audit body"),
    c("Cour des comptes", "Cour des comptes (France)", "non-US audit body"),
    c("National Audit Office", "UK National Audit Office", "non-US audit body"),
    c("OECD", "OECD", "international organisation"),
    c("IMF", "International Monetary Fund", "international organisation"),
    c("World Bank", "World Bank", "international organisation"),
    c("Gavi", "Gavi, the Vaccine Alliance (commissioned evaluations)", "international organisation"),
    c("Rhodium|CEEPR", "Rhodium Group / MIT CEEPR", "research institute"),
    c("Brookings", "Brookings Institution", "research institute"),
    c("Cato", "Cato Institute", "research institute"),
    c("Kiel Institute", "Kiel Institute for the World Economy", "research institute"),
    c("RIETI", "Research Institute of Economy, Trade and Industry (Japan)", "research institute"),
    c("Semiconductor Industry Association", "Semiconductor Industry Association (with BCG / Oxford Economics)", "industry association"),
    c("National Bureau of Economic Research|NBER", "National Bureau of Economic Research (NBER)", "academic working paper series"),
    c("American Taxation Association", "Conference working paper (American Taxation Association)", "academic working paper series"))
  for (r in rules) if (grepl(r[1], p)) return(c(r[2], r[3]))
  if (identical(status, "journal_article")) {
    j <- trimws(sub("[,:;]?\\s+[0-9(].*$", "", p))
    return(c(j, "journal"))
  }
  c(p, "other")
}
g <- t(mapply(grp, st$publisher_raw, st$publication_status, USE.NAMES = FALSE))
st$publisher_group <- g[, 1]; st$publisher_type <- g[, 2]

agg <- do.call(rbind, lapply(split(st, list(st$publisher_type, st$publisher_group), drop = TRUE), function(d)
  data.frame(publisher_group = d$publisher_group[1], publisher_type = d$publisher_type[1], n_studies = nrow(d),
             publication_status = paste(sort(unique(d$publication_status)), collapse = "; "),
             study_ids = paste(sort(d$study_id), collapse = "; "), stringsAsFactors = FALSE)))
agg <- agg[order(-agg$n_studies, agg$publisher_type, agg$publisher_group), ]
agg$source_note <- "Computed by synthesis from data/evidence_base/studies/*.yml (study.journal_or_publisher, study.publication_status), Evidence Base records dated 2026-12-12; publisher strings grouped by rule (journals by title with volume/issue removed)."
hb_write_csv(agg, file.path(P$tables, "ch14_evidence_base_publishers.csv"))

ty <- aggregate(n_studies ~ publisher_type, agg, sum); ty <- ty[order(-ty$n_studies), ]
hb_write_csv(ty, file.path(P$tables, "ch14_evidence_base_publisher_types.csv"))
print(ty); print(utils::head(agg[, 1:3], 25))

ps <- table(st$publication_status)
n_j <- sum(agg$publisher_type == "journal")
us_audit <- agg[agg$publisher_type == "US federal audit/oversight", ]
mk <- function(id, statement, value, unit, loc, rec, cav, headline = "no") data.frame(
  fact_id = id, chapter = "14", statement = statement, value = as.character(value), unit = unit,
  geography = "World (studies of many countries)", period = "Evidence Base records dated 2026-12-12",
  primary_source_id = "SRC-6900", source_location = loc, dataset = "NEIS Industrial Policy Evidence Base",
  record_id = rec, verification_status = "repository_computed", caveats = cav, exhibit_ids = "",
  headline = headline, owner = "synthesis", stringsAsFactors = FALSE)
facts <- rbind(
  mk("FACT-7000", sprintf("Of the %d Evidence Base studies, %d are journal articles, %d audits, %d reports, %d working papers, %d government evaluations and %d book chapters.",
                          nrow(st), ps[["journal_article"]], ps[["audit"]], ps[["report"]], ps[["working_paper"]], ps[["government_evaluation"]], ps[["book_chapter"]]),
     ps[["journal_article"]], "studies (journal articles)", "data/evidence_base/studies/*.yml, field study.publication_status; tables/ch14_evidence_base_publisher_types.csv",
     "studies", "Publication type as coded in each study record (AI-coded); a targeted review, not a census."),
  mk("FACT-7001", sprintf("Of the %d journal-article studies, %d appear in %d distinct journals (most often the American Economic Review, %d studies); the other %d are in institution-published journals (Brookings Papers on Economic Activity, IMF Economic Review, World Bank Research Observer) and are counted under those institutions.",
                          ps[["journal_article"]], sum(agg$n_studies[agg$publisher_type == "journal"]), n_j, agg$n_studies[agg$publisher_group == "American Economic Review"], ps[["journal_article"]] - sum(agg$n_studies[agg$publisher_type == "journal"])),
     n_j, "distinct journals", "data/evidence_base/studies/*.yml, field study.journal_or_publisher; tables/ch14_evidence_base_publishers.csv",
     "studies", "Journal titles grouped after removing volume/issue strings; minor title variants may be counted separately."),
  mk("FACT-7002", sprintf("US federal audit and oversight bodies published %d Evidence Base studies: GAO %d, DOE Office of Inspector General %d, Treasury Inspector General for Tax Administration %d and Commerce Office of Inspector General %d.",
                          sum(us_audit$n_studies),
                          us_audit$n_studies[grepl("GAO", us_audit$publisher_group)], us_audit$n_studies[grepl("DOE", us_audit$publisher_group)],
                          us_audit$n_studies[grepl("Treasury", us_audit$publisher_group)], us_audit$n_studies[grepl("Commerce", us_audit$publisher_group)]),
     sum(us_audit$n_studies), "studies", "data/evidence_base/studies/*.yml, field study.journal_or_publisher; tables/ch14_evidence_base_publishers.csv",
     "studies", "Counts the audit reports ingested so far, not all GAO or OIG work on these programs."))
hb_write_fragment(facts, "facts", "synthesis", P)
print(facts$statement)

tmpl <- data.frame(contribution_id = character(), contributor_org = character(), contact_role = character(),
                   contribution_type = character(), handbook_chapter = character(), research_question = character(),
                   data_or_study = character(), geography = character(), technology_or_sector = character(),
                   supply_chain_stage = character(), period = character(), method = character(), evidence_type = character(),
                   status = character(), public_availability = character(), licence = character(), citation = character(),
                   url = character(), related_pack_ids = character(), submitted_on = character(), notes = character())
hb_write_csv(tmpl, file.path(P$tables, "ch14_contribution_template.csv"))
