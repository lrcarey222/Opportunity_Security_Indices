# Cell context for NEIS Intelligence (the "AIB lens" on an item of intelligence): one columnar document with, for every
# assessed posture cell (economy x technology x supply-chain step), the Explorer's recommendation, posture, confidence,
# evidence, need / prize / position with their bars, suggested partners and the measured-trade trends, plus the
# Explorer's own labels so NEIS Intelligence uses the Explorer's vocabulary instead of keeping its own (the Explorer is
# the reference for every framework and term). scripts/91 writes it beside the change data
# (dashboard/public/data/changes/cell-context.<md5>.json); scripts/45 names it in changes/manifest.json.
# Pure: returns a list for jsonlite.

POSTURE_CONTEXT_SCHEMA <- "osi-cell-context"
POSTURE_CONTEXT_VERSION <- 1L

posture_context_doc <- function(tbl, techs, stage_display, thresholds, labels, created, git_commit, core_file, id_prefix = "aib:posture") {
  col <- function(n, d = NA) if (n %in% names(tbl)) tbl[[n]] else rep(d, nrow(tbl))
  keep <- !is.na(col("strategic_posture", NA_character_)) & tbl$tech %in% techs &
    !col("strategic_choice", NA_character_) %in% c(NA, "not_assessed")
  x <- tbl[keep, , drop = FALSE]
  x <- x[order(x$iso3, match(x$tech, techs), x$supply_chain), , drop = FALSE]
  cx <- function(n, d = NA) if (n %in% names(x)) x[[n]] else rep(d, nrow(x))
  r3 <- function(v) round(as.numeric(v), 3)
  slug <- function(s) gsub("(^-+|-+$)", "", gsub("[^a-z0-9]+", "-", tolower(s)))
  dep <- x$supply_chain == "Deployment"
  need <- ifelse(dep, as.numeric(cx("deployment_need")), as.numeric(cx("supply_chain_need")))
  prize_col <- if ("choice_prize" %in% names(x)) "choice_prize" else "industrial_opportunity"
  g <- as.numeric(cx("trade_momentum_raw"))
  mom_ok <- cx("trade_momentum_quality", NA_character_) %in% "ok"
  ev_status <- if (exists("evidence_status_from_shares")) evidence_status_from_shares(x, "_cp") else rep(NA_character_, nrow(x))
  partners <- lapply(seq_len(nrow(x)), function(i) {
    p <- stats::na.omit(c(cx("recommended_partner_1", NA_character_)[i], cx("recommended_partner_2", NA_character_)[i], cx("recommended_partner_3", NA_character_)[i]))
    I(as.character(p[nzchar(p)]))
  })
  cols <- list(
    id = paste(id_prefix, toupper(x$iso3), slug(x$tech), slug(x$supply_chain), sep = ":"),
    iso3 = x$iso3, tech = x$tech, stage = x$supply_chain,
    choice = cx("strategic_choice", NA_character_), posture = cx("strategic_posture", NA_character_),
    confidence = cx("posture_confidence", NA_character_), evidence = cx("stage_evidence_quality_cp", NA_character_),
    evidence_status = ev_status, borderline = cx("decision_borderline", NA_character_), pathway = cx("pathway_credible", NA_character_),
    need_type = ifelse(dep, "deployment", "supply_chain"), need = r3(need), prize = r3(cx(prize_col)), cp = r3(cx("cp_contender_pct")),
    partners = partners,
    # measured-trade trends: export growth only where momentum quality is ok (no small bases or incomplete reporting)
    export_growth = ifelse(mom_ok, r3(exp(g) - 1), NA_real_),
    world_share = r3(dplyr::coalesce(as.numeric(cx("home_share_exposure")), as.numeric(cx("home_share")))),
    china_base = r3(cx("china_share_base")), china_latest = r3(cx("china_share_t12m")),
    coercive_base = r3(cx("coercive_import_share_base")), coercive_latest = r3(cx("coercive_import_share_t12m")),
    trade_flag = cx("current_trade_flag", NA_character_), trade_source = cx("exposure_current_source", NA_character_)
  )
  cols <- lapply(cols, function(v) if (is.list(v)) v else I(unname(v)))
  wend <- suppressWarnings(max(as.numeric(cx("exposure_window_end")), na.rm = TRUE))
  list(schema = POSTURE_CONTEXT_SCHEMA, schema_version = POSTURE_CONTEXT_VERSION, created = created, git_commit = git_commit,
       core = core_file, n = nrow(x),
       meta = list(thresholds = thresholds, momentum_window_end = if (is.finite(wend)) wend else NA_real_),
       labels = list(choice = labels$choice, posture = labels$posture, evidence_status = labels$evidence_status,
                     stage = as.list(stage_display)),
       cells = cols)
}
