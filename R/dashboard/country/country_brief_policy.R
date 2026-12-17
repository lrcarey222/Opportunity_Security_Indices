# Country strategy briefs, 2026-12-08 addition (user: "update the US memo to include the latest findings from
# the policy module"): the facts of the policy section from the policy-strength module (scripts/44, the
# Explorer's country slice written by scripts/46) read against the brief's own choices with the policy
# module's goal lenses (config/policy_module/goal_lenses.yml), and, where the economy has one, its
# public-spending ledger by year (the US federal spending tracker: obligations plus Treasury tax expenditures).
# Pure: lists and data frames in, facts out. Needs country_brief.R.
#
#   slice     the Explorer country slice (policy-strength/explorer/country-<ISO3>.<h8>.json): cells with measured
#             strength s, the required levels req, and the top programmes per cell
#   means     named numeric: mean_strength of every set in the Explorer index (the peer comparison)
#   records   the set's records.yml records (policy_id, dates, status, package_id, instrument_archetype)
#   lenses    goal_lenses.yml
#   spend     NULL, or data.frame(year, tech, stage, kind = "spend" | "tax", usd[, account, activity]): in-scope
#             support by fiscal year; account and activity (File B federal account and program activity, NA for tax
#             rows) match policy_module.terminated_lines
#   te_proj   NULL, or data.frame(year, usd): the latest Treasury edition's in-scope tax expenditures by year

COUNTRY_BRIEF_POL_SRC <- c("neis_ips", "gta_nipo", "iea_pams")
COUNTRY_BRIEF_SPEND_SRC <- c("us_fed_spending", "treasury_te")
COUNTRY_BRIEF_STAGE_ORDER <- c("Extraction", "Refining", "Components", "Assembly", "Deployment", "Recovery")

# A score already on the 0-100 scale ("81").
country_brief_score100 <- function(x, src, m) {
  x <- country_brief_num(x)
  if (is.na(x)) return(NULL)
  country_brief_fv(x, as.character(country_brief_round(x)), src, m)
}

# The policy module's gap class (dashboard/src/policyStrength/data.ts gapReading): gap = max(0, required -
# measured), excess = measured - required; a cell with no record measures 0, an unscored cell with records is
# not assessed.
country_brief_gap_class <- function(required, measured, th) {
  if (is.na(required) || is.na(measured)) return("not_assessed")
  gap <- max(0, required - measured)
  excess <- measured - required
  if (excess >= th$beyond_excess_min) "beyond_goal" else if (required <= th$little_required_max) "little_required" else
    if (gap >= th$large_gap_min) "large_gap" else if (gap >= th$partial_gap_min) "partial_gap" else "on_track"
}

# The year of a record's latest dated action (announcement or implementation); NA when undated.
country_brief_record_year <- function(r) {
  d <- c(country_brief_chr(r$announcement_date), country_brief_chr(r$implementation_date))
  y <- suppressWarnings(as.integer(substr(d[!is.na(d)], 1, 4)))
  if (!length(y) || all(is.na(y))) NA_integer_ else max(y, na.rm = TRUE)
}

# A programme's name in running text: the configured short name, else the record's name up to its first colon.
country_brief_programme_name <- function(id, r, names_cfg) {
  nm <- names_cfg[[id]] %||% NULL
  if (!is.null(nm)) return(nm)
  nm <- sub(":.*$", "", country_brief_chr(r$policy_name) %||% id)
  if (is.na(nm)) id else nm
}

# A programme's dated caveat (config policy_module.programme_caveats: entries with ids, as_of, short, text, src),
# NULL when it has none.
country_brief_programme_caveat <- function(id, caveats) {
  for (k in names(caveats %||% list())) if (id %in% unlist(caveats[[k]][["ids"]])) return(caveats[[k]])
  NULL
}

# A programme's name in a step list: its running-text name, then its caveat's short note in brackets.
country_brief_programme_label <- function(id, name, caveats) {
  cv <- country_brief_programme_caveat(id, caveats)
  if (is.null(cv) || !nzchar(cv[["short"]] %||% "")) name else sprintf("%s (%s)", name, cv[["short"]])
}

# The caveats the brief cites (pol.caveats.<id>): the entries with at least one programme in `ids` (the set's
# records), the full dated text as the display.
country_brief_programme_caveat_facts <- function(caveats, ids, src = COUNTRY_BRIEF_POL_SRC) {
  caveats <- caveats %||% list()
  keep <- Filter(function(k) any(unlist(caveats[[k]][["ids"]]) %in% ids), names(caveats))
  if (!length(keep)) return(NULL)
  stats::setNames(lapply(keep, function(k) {
    z <- caveats[[k]]
    country_brief_fv(z[["as_of"]] %||% k, z[["text"]], unlist(z[["src"]]) %||% src,
                     sprintf("dated caveat on a time-limited authority (checked %s): %s", z[["as_of"]] %||% "n/a", paste(unlist(z[["ids"]]), collapse = ", ")))
  }), keep)
}

# The cell table of the policy section: one row per step with the measured strength, the level the brief's
# choice asks for (choice lens), the competitiveness level and both classes, and the top programmes.
country_brief_policy_cells <- function(slice, tb, lenses) {
  cc <- tb$cells
  th <- lenses$classes$thresholds
  req_choice <- (Filter(function(l) identical(l$id, "choice"), lenses$lenses)[[1]])$required
  rows <- lapply(slice$cells, function(x) {
    key <- paste(gsub(" ", "-", tolower(x$tech)), tolower(x$stage), sep = "-")
    i <- match(key, cc$key)
    if (is.na(i)) return(NULL)
    n <- country_brief_num(x$n)
    s <- country_brief_num(x$s)
    if (is.na(s) && identical(n, 0)) s <- 0
    choice <- cc$choice[i]
    rq <- if (choice %in% names(req_choice)) as.numeric(req_choice[[choice]]) else NA_real_
    rc <- country_brief_num(x$req$competitiveness)
    top <- x$top %||% list()
    data.frame(key = key, name = cc$name[i], tech = x$tech, stage = x$stage, choice = choice, review = if (is.null(cc$review)) NA_character_ else cc$review[i],
               s = s, n = if (is.na(n)) 0 else n, i = country_brief_num(x$i), req = rq, cls = country_brief_gap_class(rq, s, th),
               req_comp = rc, cls_comp = if (choice %in% c("preserve", "catch_up")) country_brief_gap_class(rc, s, th) else "not_assessed",
               top_ids = paste(vapply(top, function(t) t$id, ""), collapse = ";"),
               top_s = paste(vapply(top, function(t) as.character(country_brief_num(t$s)), ""), collapse = ";"), stringsAsFactors = FALSE)
  })
  out <- do.call(rbind, Filter(Negate(is.null), rows))
  out$gap <- pmax(0, out$req - out$s)
  out$excess <- out$s - out$req
  out$gap_comp <- pmax(0, out$req_comp - out$s)
  out
}

# The policy facts (facts$pol) and the rows of the policy table (facts$pol_order).
#   strong   steps whose strength reaches the module's strong bar (60, the quadrant line of scripts/44)
#   beyond   steps with more policy than the brief's choice asks (the choice lens's "beyond the goal"), Watch and
#            Partner steps only (a build call with extra policy is not a misdirection), largest excess first
#   gaps     steps short of the level their choice asks (large or partial gap), review cases left out, largest first
#   comp     Preserve and Catch Up steps short of the competitiveness level by a large gap, review cases left out
country_brief_policy_facts <- function(slice, means, records, lenses, tb, cfg, strong_bar = 60, max_rows = 12L) {
  if (is.null(slice) || !length(slice$cells)) return(NULL)
  pc <- cfg$policy_module %||% list()
  P <- COUNTRY_BRIEF_POL_SRC
  S <- "neis_strategy"
  w_cls <- lenses$classes$labels
  pm <- country_brief_policy_cells(slice, tb, lenses)
  rec <- stats::setNames(records, vapply(records, function(r) as.character(r$policy_id), ""))
  pname <- function(id) country_brief_programme_name(id, rec[[id]] %||% list(), pc$programme_names %||% list())
  ok <- is.na(pm$review)
  strong <- pm[!is.na(pm$s) & pm$s >= strong_bar, , drop = FALSE]
  strong <- strong[order(-strong$s), , drop = FALSE]
  beyond_all <- pm[pm$cls == "beyond_goal" & pm$choice %in% c("watch", "partner", "deploy_low"), , drop = FALSE]
  beyond_all <- beyond_all[order(-beyond_all$excess), , drop = FALSE]
  # producing steps apart from deployment (Watch is a producing-stage choice since the deployment priority,
  # 2026-12-11; a Low deployment priority is not one to leave unsupported, so deployment rows stay apart)
  beyond <- beyond_all[beyond_all$stage != "Deployment", , drop = FALSE]
  beyond_dep <- beyond_all[beyond_all$stage == "Deployment", , drop = FALSE]
  gaps <- pm[ok & pm$cls %in% c("large_gap", "partial_gap"), , drop = FALSE]
  gaps <- gaps[order(-gaps$gap), , drop = FALSE]
  comp <- pm[ok & pm$cls_comp %in% "large_gap", , drop = FALSE]
  comp <- comp[order(-comp$gap_comp), , drop = FALSE]

  # programmes: their best contribution to a step (the slice's top programmes per step)
  pr <- do.call(rbind, lapply(seq_len(nrow(pm)), function(i) {
    ids <- strsplit(pm$top_ids[i], ";", fixed = TRUE)[[1]]
    if (!length(ids)) return(NULL)
    data.frame(id = ids, s = as.numeric(strsplit(pm$top_s[i], ";", fixed = TRUE)[[1]]), key = pm$key[i], stringsAsFactors = FALSE)
  }))
  pr_best <- stats::aggregate(s ~ id, pr, max)
  pr_n <- stats::aggregate(key ~ id, pr, function(k) length(unique(k)))
  pr_best$n <- pr_n$key[match(pr_best$id, pr_n$id)]
  pr_best$name <- vapply(pr_best$id, pname, "")
  py <- pc$programme_years %||% list()
  pr_best$year <- vapply(pr_best$id, function(id) { y <- country_brief_record_year(rec[[id]] %||% list()); if (is.na(y) && !is.null(py[[id]])) as.integer(py[[id]]) else y }, 0L)
  pr_best$archetype <- vapply(pr_best$id, function(id) country_brief_chr(rec[[id]]$instrument_archetype) %||% NA_character_, "")
  pr_best$package <- vapply(pr_best$id, function(id) country_brief_chr(rec[[id]]$package_id) %||% NA_character_, "")
  pr_best <- pr_best[order(-pr_best$s, pr_best$name), , drop = FALSE]
  # one entry per programme name (the 45X credit is one record per technology)
  pr_best <- pr_best[!duplicated(pr_best$name), , drop = FALSE]
  top_n <- pc$top_programmes %||% 8L
  top <- utils::head(pr_best, top_n)
  trade <- unlist(pc$trade_security_archetypes %||% list())
  recent_from <- pc$recent_from %||% 2024L
  recent <- top[!is.na(top$year) & top$year >= recent_from, , drop = FALSE]
  recent_trade <- recent[recent$archetype %in% trade, , drop = FALSE]
  ira <- top[!is.na(top$year) & top$year %in% (pc$ira_years %||% c(2022L, 2023L)), , drop = FALSE]

  # the steps a programme name is printed for: the step's own leading programmes, at most two
  cell_programmes <- function(i) {
    ids <- strsplit(pm$top_ids[i], ";", fixed = TRUE)[[1]]
    if (!length(ids)) return(NULL)
    nm <- unique(vapply(ids, function(id) country_brief_programme_label(id, pname(id), pc[["programme_caveats"]]), ""))
    country_brief_list(utils::head(nm, 2), P, sprintf("the programmes that contribute most to policy strength in %s", pm$name[i]))
  }
  cells <- stats::setNames(lapply(seq_len(nrow(pm)), function(i) Filter(Negate(is.null), list(
    strength = country_brief_score100(pm$s[i], P, sprintf("policy strength in %s (0-100: need-weighted coverage of the step's constraints by instruments that fit them)", pm$name[i])),
    intensity = country_brief_score100(pm$i[i], P, sprintf("support intensity in %s (0-100)", pm$name[i])),
    required = country_brief_score100(pm$req[i], c(P, S), sprintf("the policy strength the brief's choice for %s asks for (policy module, country-choice lens)", pm$name[i])),
    reading = country_brief_word(pm$cls[i], lapply(w_cls, tolower), c(P, S), sprintf("measured policy against the level the choice asks for, %s", pm$name[i])),
    gap = if (!is.na(pm$req[i]) && !is.na(pm$s[i])) country_brief_score100(pm$gap[i], c(P, S), sprintf("points of policy strength short of the level the choice asks for, %s", pm$name[i])),
    excess = if (!is.na(pm$excess[i]) && pm$excess[i] > 0) country_brief_score100(pm$excess[i], c(P, S), sprintf("points of policy strength above the level the choice asks for, %s", pm$name[i])),
    comp_required = if (pm$choice[i] %in% c("preserve", "catch_up")) country_brief_score100(pm$req_comp[i], P, sprintf("the policy strength global competitiveness asks for in %s, by competitive position", pm$name[i])),
    comp_reading = if (pm$cls_comp[i] != "not_assessed") country_brief_word(pm$cls_comp[i], lapply(w_cls, tolower), P, sprintf("measured policy against the competitiveness level, %s", pm$name[i])),
    n_records = country_brief_count(pm$n[i], P, sprintf("policy records mapped to %s", pm$name[i])),
    programmes = cell_programmes(i)))), pm$key)

  # the strength of each stage: the mean over the stage's steps (a step with no record counts 0)
  stage <- stats::setNames(lapply(COUNTRY_BRIEF_STAGE_ORDER, function(sg) {
    x <- pm$s[pm$stage == sg]
    country_brief_score100(mean(x[!is.na(x)]), P, sprintf("mean policy strength over the %s steps", tolower(sg)))
  }), tolower(COUNTRY_BRIEF_STAGE_ORDER))

  iso3 <- slice$iso3
  mv <- means[!is.na(means)]
  rank <- sum(mv > mv[[iso3]]) + 1L
  programmes <- stats::setNames(lapply(seq_len(nrow(pr_best)), function(i) Filter(Negate(is.null), list(
    name = country_brief_fv(pr_best$id[i], pr_best$name[i], P, "a policy programme (one record of the policy-strength module)"),
    strength = country_brief_score100(pr_best$s[i], P, sprintf("the largest contribution of %s to a step's policy strength (0-100)", pr_best$name[i])),
    year = if (!is.na(pr_best$year[i])) country_brief_fv(pr_best$year[i], as.character(pr_best$year[i]), P, sprintf("the year of the latest dated action of %s (announcement or entry into force)", pr_best$name[i])),
    n_steps = country_brief_count(pr_best$n[i], P, sprintf("steps where %s is among the three programmes that contribute most", pr_best$name[i]))))),
    gsub("[^a-z0-9]+", "-", tolower(pr_best$id)))
  pkey <- function(ids) gsub("[^a-z0-9]+", "-", tolower(ids))
  L <- function(d, m) country_brief_list(d$name, c(P, S), m, d$key)
  pol <- list(
    n_records = country_brief_count(slice$records, P, "policy records of the economy's set (one per programme or instrument)"),
    mean = country_brief_score100(slice$mean_strength, P, "mean policy strength over the economy's technology x stage steps (0-100)"),
    rank = country_brief_fv(rank, country_brief_ordinal(rank), P, "rank of the economy's mean policy strength among the G20 economies covered"),
    n_sets = country_brief_count(length(mv), P, "economies with a policy-strength set (the G20 members)"),
    median = country_brief_score100(stats::median(mv), P, "the median of the covered economies' mean policy strength (0-100)"),
    strong_bar = country_brief_score100(strong_bar, P, "the bar of strong policy (0-100)"),
    stage = stage,
    cells = cells,
    programmes = programmes,
    counts = list(
      strong = country_brief_count(nrow(strong), P, "steps whose policy strength reaches the strong bar", strong$key),
      beyond = country_brief_count(nrow(beyond), c(P, S), "Watch and Partner producing steps with more policy than the choice asks", beyond$key),
      beyond_dep = country_brief_count(nrow(beyond_dep), c(P, S), "Watch deployment steps with more policy than the choice asks", beyond_dep$key),
      gaps = country_brief_count(nrow(gaps), c(P, S), "steps short of the policy their choice asks for (review cases left out)", gaps$key),
      comp = country_brief_count(nrow(comp), P, "Preserve and Catch Up steps short of the competitiveness level by a large gap", comp$key),
      top = country_brief_count(nrow(top), P, "the programmes that contribute most to a step's strength"),
      recent = country_brief_count(nrow(recent), P, sprintf("of the leading programmes, those whose latest dated action is %d or later", recent_from)),
      recent_trade = country_brief_count(nrow(recent_trade), P, sprintf("of the leading programmes, trade and security instruments whose latest dated action is %d or later", recent_from)),
      ira = country_brief_count(nrow(ira), P, "of the leading programmes, the tax credits and awards dated 2022-2023 (the IRA and its first year)")),
    lists = list(
      strong = L(strong, "steps whose policy strength reaches the strong bar, strongest first"),
      beyond = L(beyond, "Watch and Partner producing steps with more policy than the choice asks, largest excess first"),
      beyond_dep = L(beyond_dep, "Watch deployment steps with more policy than the choice asks, largest excess first"),
      gaps = L(gaps, "steps short of the policy their choice asks for, largest gap first (review cases left out)"),
      comp = L(comp, "Preserve and Catch Up steps short of the competitiveness level, largest gap first"),
      top = country_brief_list(top$name, P, "the programmes that contribute most to a step's policy strength, largest first"),
      recent = country_brief_list(recent$name, P, sprintf("leading programmes whose latest dated action is %d or later", recent_from)),
      recent_trade = country_brief_list(recent_trade$name, P, sprintf("leading trade and security programmes whose latest dated action is %d or later", recent_from)),
      ira = country_brief_list(ira$name, P, "leading programmes dated 2022-2023")),
    recent_from = country_brief_fv(recent_from, as.character(recent_from), P, "the first year counted as recent policy action"),
    extract = country_brief_fv(slice$nipo_extract, slice$nipo_extract, P, "the policy extract the records were screened from"),
    version = country_brief_fv(slice$methodology_version, slice$methodology_version, P, "the policy-strength methodology version"))
  pol$counts <- Filter(Negate(is.null), pol$counts)
  pol$caveats <- country_brief_programme_caveat_facts(pc[["programme_caveats"]], unique(c(names(rec), pr$id)))
  rows <- unique(c(utils::head(strong$key, 3), utils::head(beyond$key, 2), utils::head(gaps$key, 3)))
  list(pol = Filter(Negate(is.null), pol), order = utils::head(rows, max_rows), top_keys = pkey(top$id))
}

# The spending facts (facts$spend) from in-scope support by fiscal year.
#   early / late   the two windows compared (config policy_module.spend_windows)
#   shares         the late window's support by stage and by step
country_brief_spend_facts <- function(spend, te_proj, tb, cfg) {
  if (is.null(spend) || !nrow(spend)) return(NULL)
  pc <- cfg$policy_module %||% list()
  W <- pc$spend_windows %||% list(early = c(2018L, 2021L), late = c(2022L, 2025L))
  Sx <- COUNTRY_BRIEF_SPEND_SRC
  cc <- tb$cells
  fy <- function(y) sprintf("FY%d", y)
  win <- function(w) spend[spend$year >= w[1] & spend$year <= w[2], , drop = FALSE]
  e <- win(W$early); l <- win(W$late)
  ne <- W$early[2] - W$early[1] + 1; nl <- W$late[2] - W$late[1] + 1
  avg_e <- sum(e$usd) / ne; avg_l <- sum(l$usd) / nl
  tot_l <- sum(l$usd)
  by_year <- stats::aggregate(usd ~ year, spend, sum)
  last <- max(by_year$year)
  peak <- by_year$year[which.max(by_year$usd)]
  share_stage <- function(st) country_brief_pct(sum(l$usd[l$stage %in% st]) / tot_l, Sx, sprintf("share of in-scope federal support %s-%s going to %s", fy(W$late[1]), fy(W$late[2]), paste(tolower(st), collapse = " and ")))
  l$key <- paste(gsub(" ", "-", tolower(l$tech)), tolower(l$stage), sep = "-")
  e$key <- paste(gsub(" ", "-", tolower(e$tech)), tolower(e$stage), sep = "-")
  bc <- stats::aggregate(usd ~ key, l[l$key %in% cc$key, , drop = FALSE], sum)
  bc <- bc[order(-bc$usd), , drop = FALSE]
  be <- stats::aggregate(usd ~ key, e[e$key %in% cc$key, , drop = FALSE], sum)
  nm <- function(k) cc$name[match(k, cc$key)]
  cells <- stats::setNames(lapply(bc$key, function(k) {
    u <- bc$usd[bc$key == k]; ue <- be$usd[match(k, be$key)]
    Filter(Negate(is.null), list(
      share = country_brief_pct(u / tot_l, Sx, sprintf("share of in-scope federal support %s-%s going to %s", fy(W$late[1]), fy(W$late[2]), nm(k))),
      avg_late = country_brief_usd(u / nl, Sx, sprintf("average yearly federal support to %s, %s-%s", nm(k), fy(W$late[1]), fy(W$late[2]))),
      avg_early = country_brief_usd(if (is.na(ue)) 0 else ue / ne, Sx, sprintf("average yearly federal support to %s, %s-%s", nm(k), fy(W$early[1]), fy(W$early[2])))))
  }), bc$key)
  top3 <- utils::head(bc$key, pc$spend_top %||% 3L)
  out <- list(
    early_years = country_brief_fv(W$early, sprintf("%s-%s", fy(W$early[1]), fy(W$early[2])), Sx, "the earlier window of federal fiscal years"),
    late_years = country_brief_fv(W$late, sprintf("%s-%s", fy(W$late[1]), fy(W$late[2])), Sx, "the later window of federal fiscal years"),
    avg_early = country_brief_usd(avg_e, Sx, "average yearly in-scope federal support (obligations plus tax expenditures), earlier window"),
    avg_late = country_brief_usd(avg_l, Sx, "average yearly in-scope federal support (obligations plus tax expenditures), later window"),
    multiple = country_brief_fv(avg_l / avg_e, sprintf("%s times", format(country_brief_round(avg_l / avg_e, 1), nsmall = 1)), Sx, "the later window's yearly average as a multiple of the earlier one's"),
    peak_year = country_brief_fv(peak, fy(peak), Sx, "the fiscal year of the most in-scope federal support"),
    peak = country_brief_usd(by_year$usd[by_year$year == peak], Sx, "in-scope federal support in the peak fiscal year"),
    last_year = country_brief_fv(last, fy(last), Sx, "the latest fiscal year of the ledger"),
    last = country_brief_usd(by_year$usd[by_year$year == last], Sx, "in-scope federal support in the latest fiscal year"),
    tax_share = country_brief_pct(sum(l$usd[l$kind == "tax"]) / tot_l, Sx, "share of the later window's support given as tax expenditures"),
    share = list(
      deployment = share_stage("Deployment"),
      manufacturing = share_stage(c("Components", "Assembly")),
      refining = share_stage("Refining"),
      extraction = share_stage("Extraction"),
      recovery = share_stage("Recovery")),
    top_share = country_brief_pct(sum(bc$usd[bc$key %in% top3]) / tot_l, Sx, "share of the later window's support going to the three largest steps"),
    cells = cells,
    lists = list(top = country_brief_list(nm(top3), Sx, "the steps that receive the most federal support in the later window, largest first", top3)))
  # obligations of programmes since terminated (policy_module.terminated_lines): kept in every total above
  tl <- pc[["terminated_lines"]] %||% list()
  if (length(tl) && all(c("account", "activity") %in% names(spend))) {
    term <- Filter(Negate(is.null), stats::setNames(lapply(names(tl), function(k)
      country_brief_terminated_facts(spend, tl[[k]], W, peak, by_year$usd[by_year$year == peak])), names(tl)))
    if (length(term)) out$terminated <- term
  }
  if (!is.null(te_proj) && nrow(te_proj) >= 3) {
    te_proj <- te_proj[order(te_proj$year), , drop = FALSE]
    y0 <- te_proj$year[1]; y2 <- y0 + (pc$te_horizon %||% 2L)
    if (y2 %in% te_proj$year) {
      v0 <- te_proj$usd[1]; v2 <- te_proj$usd[te_proj$year == y2]
      out$te <- list(
        base_year = country_brief_fv(y0, fy(y0), "treasury_te", "the first fiscal year of Treasury's latest tax-expenditure edition"),
        base = country_brief_usd(v0, "treasury_te", "in-scope energy tax expenditures in that year (Treasury's latest edition)"),
        proj_year = country_brief_fv(y2, fy(y2), "treasury_te", "the projection year"),
        proj = country_brief_usd(v2, "treasury_te", "in-scope energy tax expenditures Treasury projects for that year"),
        change = country_brief_pct(1 - v2 / v0, "treasury_te", "the fall Treasury projects in in-scope energy tax expenditures between the two years"))
    }
  }
  out
}

# The facts of one terminated spending line (config policy_module.terminated_lines.<id>: account, program_activity,
# label, status, src): its obligations over the ledger window, in the later window and in the peak year, and their
# share of the peak year's support. NULL when the ledger holds none of it. The totals are not changed: the money
# was obligated; the facts say it is no longer ongoing support.
country_brief_terminated_facts <- function(spend, z, W, peak, peak_usd, src = COUNTRY_BRIEF_SPEND_SRC[1]) {
  hit <- spend$kind == "spend" & spend$account %in% unlist(z[["account"]]) & toupper(spend$activity) %in% toupper(unlist(z[["program_activity"]]))
  hit[is.na(hit)] <- FALSE
  s <- spend[hit, , drop = FALSE]
  if (!nrow(s) || sum(s$usd) <= 0) return(NULL)
  Sx <- unique(c(src, unlist(z[["src"]])))
  fy <- function(y) sprintf("FY%d", y)
  lab <- z[["label"]] %||% "terminated programmes"
  late <- sum(s$usd[s$year >= W$late[1] & s$year <= W$late[2]])
  pk <- sum(s$usd[s$year == peak])
  # the years that carry the money (at least 1% of the line's obligations; stray adjustments left out)
  by_y <- stats::aggregate(usd ~ year, s, sum)
  yrs <- sort(by_y$year[by_y$usd >= 0.01 * sum(s$usd)])
  Filter(Negate(is.null), list(
    label = country_brief_fv(lab, lab, Sx, "programmes whose obligations are in the ledger but whose termination has since been ordered (its status says whether it stands)"),
    status = country_brief_fv(z[["status"]], z[["status"]], Sx, sprintf("the status of %s", lab)),
    total = country_brief_usd(sum(s$usd), Sx, sprintf("obligations of %s in the ledger window (kept in every total)", lab)),
    late = country_brief_usd(late, Sx, sprintf("obligations of %s, %s-%s", lab, fy(W$late[1]), fy(W$late[2]))),
    peak = if (pk > 0) country_brief_usd(pk, Sx, sprintf("obligations of %s in the peak fiscal year", lab)),
    peak_share = if (pk > 0 && !is.na(peak_usd) && peak_usd > 0) country_brief_pct(pk / peak_usd, Sx, sprintf("share of the peak fiscal year's in-scope federal support from %s", lab)),
    years = country_brief_fv(I(yrs), if (length(yrs) > 1) sprintf("%s-%s", fy(min(yrs)), fy(max(yrs))) else fy(yrs), Sx, sprintf("the fiscal years with obligations of %s", lab))))
}

# The generated tables of the policy section.
country_brief_policy_tables <- function(facts) {
  if (is.null(facts$pol)) return(list())
  t <- function(path, filter = NULL) country_brief_tok(facts, path, filter)
  k <- function(key, f, filter = NULL) t(paste("pol.cells", key, f, sep = "."), filter)
  out <- list()
  out$policy_module <- list(head = c("Step", "Choice", "Policy strength", "Level the choice asks", "Reading", "Leading programmes"),
                            rows = lapply(facts$pol_order %||% character(), function(key) c(t(paste("cells", key, "name", sep = "."), "cap"), t(paste("cells", key, "choice", sep = ".")),
                                                                                           k(key, "strength"), k(key, "required"), k(key, "reading", "cap"), k(key, "programmes", "cap"))))
  if (!is.null(facts$spend)) {
    sk <- names(facts$spend$cells)[seq_len(min(3L, length(facts$spend$cells)))]
    out$spending <- list(head = c("Step", "Choice", "Federal support a year, earlier window", "Federal support a year, later window", "Share of the later window", "Policy strength"),
                         rows = lapply(sk, function(key) c(t(paste("cells", key, "name", sep = "."), "cap"), t(paste("cells", key, "choice", sep = ".")),
                                                           t(paste("spend.cells", key, "avg_early", sep = ".")), t(paste("spend.cells", key, "avg_late", sep = ".")),
                                                           t(paste("spend.cells", key, "share", sep = ".")), k(key, "strength"))))
  }
  out
}
