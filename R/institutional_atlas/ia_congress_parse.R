# Institutional Atlas: pure parsers for Congress.gov / GovInfo congressional data.
# No IO here: callers pass parsed XML documents or lists (scripts/70_pull_atlas_congress.R reads them).

ia_xml_text <- function(node, xpath) {
  x <- xml2::xml_find_first(node, xpath)
  if (inherits(x, "xml_missing")) return(NA_character_)
  v <- xml2::xml_text(x)
  if (!nzchar(v)) NA_character_ else v
}

# One BILLSTATUS document -> list of data frames (bill, committees, reports, laws, actions).
ia_parse_billstatus <- function(doc, legislation_id, source_url, accessed) {
  bill <- xml2::xml_find_first(doc, "/billStatus/bill")
  laws <- xml2::xml_find_all(bill, "./laws/item")
  law_df <- data.frame(
    legislation_id = rep(legislation_id, length(laws)),
    law_type = vapply(laws, ia_xml_text, "", xpath = "./type"),
    public_law = vapply(laws, ia_xml_text, "", xpath = "./number"),
    stringsAsFactors = FALSE
  )
  title <- ia_xml_text(bill, "./title")
  titles <- xml2::xml_find_all(bill, "./titles/item")
  short_titles <- unique(vapply(titles, ia_xml_text, "", xpath = "./title")[
    grepl("Short Title", vapply(titles, ia_xml_text, "", xpath = "./titleType"))])
  bill_df <- data.frame(
    legislation_id = legislation_id,
    congress = as.integer(ia_xml_text(bill, "./congress")),
    bill_type = tolower(ia_xml_text(bill, "./type")),
    bill_number = ia_xml_text(bill, "./number"),
    title = title,
    short_titles = paste(utils::head(short_titles, 8), collapse = " | "),
    introduced_date = ia_xml_text(bill, "./introducedDate"),
    origin_chamber = ia_xml_text(bill, "./originChamber"),
    policy_area = ia_xml_text(bill, "./policyArea/name"),
    public_law = paste(law_df$public_law[!is.na(law_df$public_law)], collapse = ";"),
    latest_action_date = ia_xml_text(bill, "./latestAction/actionDate"),
    latest_action = ia_xml_text(bill, "./latestAction/text"),
    source_url = source_url,
    date_accessed = accessed,
    stringsAsFactors = FALSE
  )

  cm_rows <- list()
  add_cm <- function(item, parent_code = NA_character_) {
    code <- ia_xml_text(item, "./systemCode")
    acts <- xml2::xml_find_all(item, "./activities/item")
    if (!length(acts)) acts <- list(NULL)
    for (a in acts) {
      cm_rows[[length(cm_rows) + 1]] <<- data.frame(
        legislation_id = legislation_id,
        committee_code = code,
        committee_name = ia_xml_text(item, "./name"),
        chamber = ia_xml_text(item, "./chamber"),
        parent_code = parent_code,
        activity = if (is.null(a)) NA_character_ else ia_xml_text(a, "./name"),
        activity_date = if (is.null(a)) NA_character_ else substr(ia_xml_text(a, "./date"), 1, 10),
        stringsAsFactors = FALSE
      )
    }
  }
  for (it in xml2::xml_find_all(bill, "./committees/item")) {
    add_cm(it)
    code <- ia_xml_text(it, "./systemCode")
    for (sub in xml2::xml_find_all(it, "./subcommittees/item")) add_cm(sub, code)
  }
  cm_df <- if (length(cm_rows)) do.call(rbind, cm_rows) else
    data.frame(legislation_id = character(), committee_code = character(), committee_name = character(),
               chamber = character(), parent_code = character(), activity = character(),
               activity_date = character(), stringsAsFactors = FALSE)

  reps <- xml2::xml_find_all(bill, "./committeeReports/committeeReport")
  rep_df <- data.frame(legislation_id = rep(legislation_id, length(reps)),
                       report_citation = vapply(reps, ia_xml_text, "", xpath = "./citation"),
                       stringsAsFactors = FALSE)

  acts <- xml2::xml_find_all(bill, "./actions/item")
  act_df <- data.frame(
    legislation_id = rep(legislation_id, length(acts)),
    action_date = vapply(acts, ia_xml_text, "", xpath = "./actionDate"),
    action_type = vapply(acts, ia_xml_text, "", xpath = "./type"),
    action_code = vapply(acts, ia_xml_text, "", xpath = "./actionCode"),
    text = vapply(acts, ia_xml_text, "", xpath = "./text"),
    stringsAsFactors = FALSE
  )
  # Keep the legislative milestones only (the full action list is in the cached XML).
  keep <- act_df$action_type %in% c("IntroReferral", "Committee", "Calendars", "Floor", "President",
                                     "BecameLaw", "ResolvingDifferences", "Veto", "Discharge")
  act_df <- unique(act_df[keep & !is.na(act_df$action_date), ])
  list(bill = bill_df, committees = unique(cm_df), reports = unique(rep_df), laws = law_df, actions = act_df)
}

# Congress.gov /committee/{congress}/{chamber} JSON (parsed list) -> data frame.
ia_parse_committee_list <- function(js, congress, accessed) {
  cs <- js$committees
  if (is.null(cs) || !length(cs)) return(NULL)
  get <- function(x, k) if (is.null(x[[k]])) NA_character_ else as.character(x[[k]])
  data.frame(
    committee_code = vapply(cs, get, "", k = "systemCode"),
    name = vapply(cs, get, "", k = "name"),
    chamber = vapply(cs, get, "", k = "chamber"),
    committee_type = vapply(cs, get, "", k = "committeeTypeCode"),
    parent_code = vapply(cs, function(x) if (is.null(x$parent)) NA_character_ else as.character(x$parent$systemCode), ""),
    congress = as.integer(congress),
    update_date = substr(vapply(cs, get, "", k = "updateDate"), 1, 10),
    date_accessed = accessed,
    stringsAsFactors = FALSE
  )
}

# BILLSTATUS committee activity -> legislation_committee crosswalk (one row per bill x committee x activity, earliest
# date). Pure; no xml2 needed. Rows are source_checked: they are read directly from the official GovInfo bulk data.
ia_legislation_committee_rows <- function(bill_committees, legislation_ids, accessed) {
  bc <- bill_committees[bill_committees$legislation_id %in% legislation_ids & !is.na(bill_committees$activity), ]
  if (!nrow(bc)) return(NULL)
  bc$activity <- tolower(bc$activity)
  bc <- bc[order(bc$legislation_id, bc$committee_code, bc$activity, bc$activity_date), ]
  bc <- bc[!duplicated(bc[c("legislation_id", "committee_code", "activity")]), ]
  data.frame(legislation_id = bc$legislation_id, committee_id = bc$committee_code, activity = bc$activity,
             activity_date = bc$activity_date, source_id = paste0("billstatus_", bc$legislation_id),
             source_location = paste0("GovInfo BILLSTATUS committees (", bc$committee_name, ")"),
             effective_date = bc$activity_date, date_accessed = accessed, geography = "United States (federal)",
             verification_status = "source_checked",
             limitations = "Referral and committee activity do not establish exclusive jurisdiction",
             stringsAsFactors = FALSE)
}
