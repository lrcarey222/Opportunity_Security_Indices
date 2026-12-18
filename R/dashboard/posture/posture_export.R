# The six-stage posture bundle of the Explorer (dashboard/public/data/posture), schema 2: the canonical
# decision (scripts/26: Need -> Prize -> Position -> Choice -> Policy alignment) in the shape the Country,
# Sector and AIB views read (dashboard/src/posture/contract.ts, detail.ts). One core document with every
# country x technology x six-stage cell in columns, the decision thresholds, the stage display names, the
# node phrase table and the allied division of labour; and one detail document per country for the
# five-question cell drawer (NEED, PRIZE, POSITION, CHOICE, POLICY ALIGNMENT). A v1 core (Need x
# Opportunity quadrants) is refused by the app. Pure: scripts/91_export_posture_data.R writes the files.
#
# Yards (2026-10-30, additive within schema 2: the app ignores what it does not read): the core carries the
# cell's yard roll-up (yd, coded) and the market prize (io) beside the prize the choice read (prize: the
# strategic industrial value under prize_measure strategic_value, named in meta.prize_measure); the detail
# carries the strategic-value families, the large-yard case and the cell's yard, roll-up and child layers.

POSTURE_SCHEMA <- "osi-posture"
# 3 (2026-12-11): Deploy High / Medium / Low at Deployment & Use replaces Accelerate / Watch there
POSTURE_SCHEMA_VERSION <- 3L
POSTURE_CODE <- c(secure = "S", compete = "C", deploy = "D", not_assessed = "N")
POSTURE_BUDGET_CORE <- 3 * 1024^2
# 160 KiB (128 until 2026-10-30): the yard children, strategic-value families and large-yard case add about
# 25 KiB to the largest country documents, which were at 123 KiB.
POSTURE_BUDGET_DETAIL <- 160 * 1024
# The cell's yard roll-up in the core (yard_rollup.R SP_YARD_ROLLUPS): S small, M medium, L large; mixed as the
# yards it spans.
POSTURE_YARD_CODE <- c(small = "S", medium = "M", large = "L", mixed_high_medium = "SM", mixed_medium_low = "ML",
                       mixed_high_low = "SL", mixed_high_medium_low = "SML")
POSTURE_SCENARIO_LABELS <- list(current_policy = "Current policy", national_commitments = "National commitments",
                                climate_aligned = "Climate-aligned")

# Direction of current trade momentum from the log export growth: up above +band, down below -band.
posture_momentum_arrow <- function(raw, band = 0.1) {
  ifelse(is.na(raw), NA_character_, ifelse(raw > band, "up", ifelse(raw < -band, "down", "flat")))
}

# "Aug 2026" from a period label "Sep 2025 - Aug 2026".
posture_through <- function(period) {
  p <- stats::na.omit(unique(period))
  if (!length(p)) return(NA_character_)
  trimws(sub("^.* - ", "", p[1]))
}

posture_r3 <- function(x) ifelse(is.na(x), NA_real_, round(x, 3))

# The prize the choice read (decision_engine.R choice_prize: strategic_industrial_value or industrial_opportunity)
# and its measure; a table that predates the strategic value carries the market prize.
posture_prize_col <- function(x) if ("choice_prize" %in% names(x)) "choice_prize" else "industrial_opportunity"
posture_prize_measure <- function(x) {
  if (!"choice_prize" %in% names(x) || !"prize_measure" %in% names(x)) return("market")
  m <- stats::na.omit(unique(as.character(x$prize_measure)))
  if (length(m)) m[1] else "market"
}

# A ";"-separated list as an array (NULL when empty); I() keeps a single item an array.
posture_list <- function(x) {
  if (is.null(x) || length(x) != 1 || is.na(x) || !nzchar(x)) return(NULL)
  s <- setdiff(trimws(strsplit(x, ";", fixed = TRUE)[[1]]), "")
  if (length(s)) I(s) else NULL
}

# The cell's child layers (yard_rollup.R yard_children, a JSON array of {layer_id, label, yard, choice, variant,
# reason}) as a compact array the detail document writes whatever its length: {layer_id, yard, choice, variant}.
# The label and the node-level evidence (the large-yard signals, the industrial-commons and future-option values)
# are in the core's yf_nodes once; the drawer composes each child's reason from them, so 214 documents do not
# repeat them (they took the largest drawer documents over the size budget).
posture_yard_children <- function(x) {
  if (is.null(x) || length(x) != 1 || is.na(x) || !nzchar(x)) return(NULL)
  j <- tryCatch(jsonlite::fromJSON(x, simplifyVector = FALSE), error = function(e) NULL)
  if (is.null(j) || !length(j)) return(NULL)
  I(lapply(j, function(ch) Filter(Negate(is.null), ch[c("layer_id", "yard", "choice", "variant")])))
}

# The large-yard signals in a fixed order (strategic_value.R SP_LY_SIGNALS): the core's yf_nodes and a detail
# exception name them by 0-based index into meta.large_yard_signals.
POSTURE_LY_SIGNALS <- c("mature", "passive", "standardized", "substitutable", "easy_qualification", "diversified",
                        "low_learning", "low_spillover", "low_differentiation", "commoditized")
posture_ly_index <- function(x) {
  s <- posture_list(x)
  if (is.null(s)) NULL else I(as.integer(match(s, POSTURE_LY_SIGNALS) - 1L))
}

# The node-level Yards & Fences evidence, one row per producing-stage node (layer_id "stage") and sensitive
# layer: the large-yard case (case, n, signals, unknown, floor) and the strategic-value families that do not
# depend on the country (industrial commons, future option, the observed counts, the market-only cap), each the
# modal value across countries (they vary by country for 2 of 55 nodes, where a country's own value is in its
# detail document). A Deployment & Use layer (EV charging management) has a row too, for its label: the
# Strategy Map and the fence lists name every layer (2026-10-31). x: the cell table; layers:
# strategic_posture_layers_tbl (optional).
posture_yf_node_rows <- function(x, layers = NULL) {
  cols <- c("tech", "supply_chain", "layer_id", "layer_label", "large_yard_case", "large_yard_n", "large_yard_signals",
            "large_yard_unknown", "large_yard_floor", "siv_commons", "siv_option", "siv_commons_n", "siv_option_n", "siv_cap")
  pick <- function(d, layer, deployment = FALSE) {
    d <- as.data.frame(d)
    if (!"layer_id" %in% names(d)) d$layer_id <- layer
    for (cl in setdiff(cols, names(d))) d[[cl]] <- NA
    d[deployment | d$supply_chain != "Deployment", cols, drop = FALSE]
  }
  rows <- pick(x, "stage")
  if (!is.null(layers) && nrow(layers)) rows <- rbind(rows, pick(layers, NA_character_, deployment = TRUE))
  rows$key <- paste(rows$tech, rows$supply_chain, rows$layer_id, sep = "|")
  modal <- function(v) {
    v <- v[!is.na(v)]
    if (!length(v)) return(NA)
    tb <- table(as.character(v))
    out <- names(tb)[which.max(tb)]
    if (is.logical(v)) as.logical(out) else if (is.numeric(v)) as.numeric(out) else out
  }
  keys <- unique(rows$key)
  out <- lapply(keys, function(k) {
    r <- rows[rows$key == k, , drop = FALSE]
    c(list(key = k, label = modal(r$layer_label)), lapply(r[, cols[-(1:4)], drop = FALSE], modal))
  })
  stats::setNames(out, keys)
}

# The core's yf_nodes, columnar: key "tech|stage|layer_id", label (layers only), the large-yard case and its
# signals as indexes into meta.large_yard_signals, and the country-invariant strategic-value families.
posture_yf_nodes <- function(nodes) {
  if (!length(nodes)) return(NULL)
  get <- function(f) lapply(nodes, function(n) n[[f]])
  num <- function(f) I(unname(vapply(get(f), function(v) if (is.null(v) || is.na(v)) NA_real_ else posture_r3(as.numeric(v)), numeric(1))))
  lgl <- function(f) I(unname(vapply(get(f), function(v) if (is.null(v) || is.na(v)) NA else as.logical(v), logical(1))))
  chr <- function(f) I(unname(vapply(get(f), function(v) if (is.null(v) || is.na(v)) NA_character_ else as.character(v), character(1))))
  idx <- function(f) I(unname(lapply(get(f), function(v) {
    i <- if (is.null(v) || is.na(v)) NULL else posture_ly_index(v)
    if (is.null(i)) I(integer()) else i
  })))
  list(key = I(unname(names(nodes))), label = chr("label"), case = lgl("large_yard_case"), n = num("large_yard_n"),
       s = idx("large_yard_signals"), u = idx("large_yard_unknown"), floor = lgl("large_yard_floor"),
       commons = num("siv_commons"), option = num("siv_option"), commons_n = num("siv_commons_n"),
       option_n = num("siv_option_n"), cap = chr("siv_cap"))
}

# Evidence words as the Explorer grammar reads them (spec XX): strong | moderate | weak. The engine
# writes high | medium | low | none, and the core carries those raw words (the TS contract normalises them
# once, normalizeEvidence() in dashboard/src/posture/contract.ts, and keeps the raw word as evidenceRaw);
# this is the R mirror of that mapping, for R-side readers and tests.
posture_evidence_word <- function(x) {
  unname(c(high = "strong", medium = "moderate", moderate = "moderate", strong = "strong", low = "weak", none = "weak",
           weak = "weak")[as.character(x)])
}

# The four deployment cases of one cell row as the compact detail string (see the need block): NULL where the
# row has no case status at all.
posture_case_string <- function(r) {
  cs <- c("security", "climate", "demand", "integration")
  get <- function(n) if (n %in% names(r) && length(r[[n]]) && !is.na(r[[n]])) r[[n]] else NULL
  parts <- vapply(cs, function(k) {
    st <- get(paste0("dn_case_", k, "_status"))
    if (is.null(st)) return("")
    if (st == "assessed") {
      v <- get(paste0("dn_case_", k))
      if (is.null(v)) return("na")
      return(paste0(round(100 * as.numeric(v)), if (isFALSE(as.logical(get(paste0("dn_case_", k, "_material"))))) "*" else ""))
    }
    unname(c(not_assessed = "na", not_measured = "nm", not_applicable = "x")[st] %||% "")
  }, character(1))
  if (all(parts == "")) NULL else paste(parts, collapse = ";")
}

# The relevant Need of a cell: supply_chain_need at the producing stages, deployment_need at Deployment.
posture_need <- function(x) {
  dn <- if ("deployment_need" %in% names(x)) x$deployment_need else rep(NA_real_, nrow(x))
  ifelse(x$supply_chain == "Deployment", dn, x$supply_chain_need)
}

# The Deploy priority lenses as one compact string (detail.ts parseDeployLenses): "s;w;na:bnef_national" for
# security strong, demand weak, climate not assessed, with the climate basis. NULL off Deployment or without lenses.
posture_lens_string <- function(r) {
  code <- function(v) { v <- if (is.null(v) || length(v) == 0) NA_character_ else as.character(v)[1]
                        if (is.na(v) || !nzchar(v)) "na" else if (v == "strong") "s" else if (v == "weak") "w" else "na" }
  get <- function(nm) if (nm %in% names(r)) r[[nm]] else NA_character_
  if (all(vapply(c("lens_security", "lens_demand", "lens_climate"), function(nm) is.na(get(nm)[1]), logical(1)))) return(NULL)
  b <- get("climate_basis")[1]
  paste0(code(get("lens_security")), ";", code(get("lens_demand")), ";", code(get("lens_climate")),
         if (!is.na(b) && nzchar(b)) paste0(":", b) else "")
}

# Stop on a cell that breaks the framework's invariants (the app refuses such a core): Compete has a mode
# and no deploy mode, Deploy a deploy mode and no mode, Secure / not assessed neither; no Compete at
# Deployment; a Deploy priority (High / Medium / Low) only at Deployment.
posture_check_invariants <- function(x) {
  p <- x$strategic_posture
  m <- x$compete_mode
  dm <- x$deploy_mode
  dep <- x$supply_chain == "Deployment"
  bad <- c(
    compete_without_mode = sum(p %in% "compete" & (is.na(m) | !is.na(dm))),
    deploy_without_deploy_mode = sum(p %in% "deploy" & (is.na(dm) | !is.na(m))),
    secure_or_unassessed_with_mode = sum(p %in% c("secure", "not_assessed") & (!is.na(m) | !is.na(dm))),
    compete_at_deployment = sum(p %in% "compete" & dep),
    deploy_priority_off_deployment = sum(dm %in% c("deploy_high", "deploy_medium", "deploy_low") & !dep),
    # Deployment cells are never Watch now (deploy_priority.R)
    watch_at_deployment = sum(dm %in% "watch" & dep),
    # the deployment case tag only on Deploy cells at Deployment (decision_engine.R deploy_case)
    deploy_case_off_deployment = if ("deploy_case" %in% names(x)) sum(!is.na(x$deploy_case) & !(p %in% "deploy" & dep)) else 0L,
    watch_kind_off_deployment_low = if ("watch_kind" %in% names(x)) sum(!is.na(x$watch_kind) & !(dm %in% "deploy_low" & dep)) else 0L,
    unknown_posture = sum(!p %in% names(POSTURE_CODE))
  )
  if (any(bad > 0)) stop("posture bundle: cells break the framework invariants: ",
                         paste(names(bad)[bad > 0], bad[bad > 0], sep = " ", collapse = ", "), call. = FALSE)
  invisible(TRUE)
}

# The scenario each Deployment Need family is assessed on, from the cell table (deployment_need.R writes
# dn_<family>_scenario); defaults where the table carries none.
posture_family_scenarios <- function(x) {
  pick <- function(n, default) {
    v <- if (n %in% names(x)) stats::na.omit(unique(as.character(x[[n]]))) else character()
    if (length(v)) v[1] else default
  }
  list(demand = pick("dn_demand_scenario", "current_policy"), policy_gap = pick("dn_policy_gap_scenario", "national_commitments"),
       system = pick("dn_system_scenario", NA_character_))
}

# The core document. tbl: strategic_position_tbl (scripts/26). division: strategic_aib_division_tbl.
# countries: iso3, name, tier (coalition tier: core / partner / none). cfg: config/strategic_position.yml
# (headline_techs, decision_framework thresholds, node_phrases). stage_display: named character, stage id ->
# display name (config/supply_chain_stages.yml labels). treat_as_allied: config/aib_strategic_layer.yml
# allied.treat_as_allied, the economies outside the core / partner tiers that are treated as allied; with it,
# aib_header.members counts the trusted network (2026-11-25, user decision: "allied" is one set, the 64
# economies), and aib_header.allied_members the economies it adds. Default none: members are the two tiers.
posture_core_doc <- function(tbl, division, countries, cfg, created, git_commit = NA_character_, momentum_band = 0.1,
                             stage_display = NULL, layers = NULL, treat_as_allied = character()) {
  techs <- unlist(cfg$headline_techs %||% sort(unique(tbl$tech)))
  stages <- SUPPLY_CHAIN_STAGES
  x <- tbl[!is.na(tbl$strategic_posture) & tbl$tech %in% techs, , drop = FALSE]
  x <- x[order(x$iso3, match(x$tech, techs), match(x$supply_chain, stages)), , drop = FALSE]
  posture_check_invariants(x)
  isos <- sort(unique(x$iso3))
  cty <- countries[match(isos, countries$iso3), , drop = FALSE]
  cty$iso3 <- isos
  cty$name <- dplyr::coalesce(cty$name, x$Country[match(isos, x$iso3)])
  cty$tier <- dplyr::coalesce(cty$tier, "none")
  df <- cfg$decision_framework %||% list()
  col <- function(n) if (n %in% names(x)) x[[n]] else rep(NA, nrow(x))
  cells <- list(
    c = match(x$iso3, isos) - 1L,
    t = match(x$tech, techs) - 1L,
    s = match(x$supply_chain, stages) - 1L,
    p = unname(POSTURE_CODE[x$strategic_posture]),
    m = col("compete_mode"),
    dm = col("deploy_mode"),
    # the deployment case tag (security / climate / demand / integration, two joined by "+", or none); Deployment only
    dc = col("deploy_case"),
    # the kind of deployment Watch is on the detail only (watch_kind and its watch reason): the core is at its
    # 2.4 MiB budget (2026-11-17); cells.wk stays optional in the contract
    need = posture_r3(posture_need(x)),
    prize = posture_r3(col(posture_prize_col(x))),
    cp = posture_r3(col("cp_contender_pct")),
    v = col("posture_variant"),
    sec = col("security_rationale"),
    nt = col("need_type"),
    # the measured share (an economy a partial listing omits: its lower bound), not the engine's bracket
    share = posture_r3(dplyr::coalesce(col("home_share_exposure"), col("home_share"))),
    pw = col("pathway_credible"),
    bd = col("decision_borderline"),
    conf = col("posture_confidence"),
    fl = col("consistency_flag"),
    ev = col("stage_evidence_quality_cp"),   # raw high | medium | low | none (contract.ts normalises)
    al = col("policy_alignment"),
    alc = col("policy_alignment_confidence"),
    alf = col("policy_alignment_flag"),
    p1 = col("recommended_partner_1"),
    gap = col("partner_gap"),
    mom = posture_momentum_arrow(col("trade_momentum_raw"), momentum_band),
    mq = col("trade_momentum_quality")
  )
  # the market prize beside the strategic industrial value, and the yard roll-up, where the table has them
  if ("choice_prize" %in% names(x)) cells$io <- posture_r3(col("industrial_opportunity"))
  if ("yard_rollup" %in% names(x)) cells$yd <- unname(POSTURE_YARD_CODE[as.character(x$yard_rollup)])
  # the evidence basis (change layer: one-letter code of the dominant variable-stage evidence status, computed by
  # scripts/91 as evidence_status_code), where the table has it
  if ("evidence_status_code" %in% names(x)) cells$es <- col("evidence_status_code")
  cells <- lapply(cells, function(v) I(unname(v)))
  div <- division[division$tech %in% techs, , drop = FALSE]
  dcol <- function(n) if (n %in% names(div)) div[[n]] else rep(NA, nrow(div))
  tier_members <- countries$iso3[countries$tier %in% c("core", "partner")]
  allied_extra <- setdiff(unique(toupper(as.character(unlist(treat_as_allied)))), c(tier_members, NA_character_, ""))
  members <- c(tier_members, allied_extra)
  priority <- div$partner_demand + div$secure_demand > 0
  covered <- !div$aib_gap %in% c("no_trusted_supplier", "single_point_of_failure")
  sd <- stage_display %||% stats::setNames(stages, stages)
  phrases <- cfg$node_phrases %||% list()
  list(
    schema = POSTURE_SCHEMA,
    schema_version = POSTURE_SCHEMA_VERSION,
    created = created,
    git_commit = git_commit,
    meta = list(
      techs = I(techs), stages = I(stages),
      stage_display = as.list(sd[stages]),
      benchmark_period = unique(stats::na.omit(col("trade_benchmark_period")))[1],
      momentum_period = unique(stats::na.omit(col("trade_momentum_period")))[1],
      momentum_previous_period = unique(stats::na.omit(col("trade_momentum_previous_period")))[1],
      momentum_through = posture_through(col("trade_momentum_period")),
      momentum_band = momentum_band,
      thresholds = list(need = df$need_threshold %||% 0.67, prize = df$prize_threshold %||% 0.6, cp = df$cp_preserve_pct %||% 0.75,
                        deployment = df$deployment_threshold %||% 0.6, borderline_band = df$borderline_band %||% 0.05,
                        cp_strict = isTRUE(df$cp_preserve_strict)),
      # what cells.prize holds: strategic_value (strategic_industrial_value) or market (industrial_opportunity)
      prize_measure = posture_prize_measure(x),
      yard_codes = as.list(POSTURE_YARD_CODE),
      # the node-level Yards & Fences evidence (posture_yf_nodes()), and the signal names its indexes point to
      large_yard_signals = I(POSTURE_LY_SIGNALS),
      yf_nodes = if (any(c("large_yard_case", "siv_commons") %in% names(x))) posture_yf_nodes(posture_yf_node_rows(x, layers)) else NULL,
      scenario_labels = POSTURE_SCENARIO_LABELS,
      family_scenarios = posture_family_scenarios(x),
      phrases = phrases[intersect(names(phrases), paste(rep(techs, each = length(stages)), stages, sep = "|"))],
      core_members = sum(countries$tier %in% "core"),
      partner_members = sum(countries$tier %in% "partner")
    ),
    countries = list(iso3 = I(cty$iso3), name = I(cty$name), tier = I(cty$tier)),
    cells = cells,
    division = list(
      t = I(match(div$tech, techs) - 1L), s = I(match(div$supply_chain, stages) - 1L),
      primary = I(div$primary_holder), primary_share = I(posture_r3(div$primary_share)),
      backup_1 = I(div$backup_1), backup_1_share = I(posture_r3(div$backup_1_share)),
      backup_2 = I(div$backup_2), backup_2_share = I(posture_r3(div$backup_2_share)),
      redundancy = I(div$redundancy), allied_share = I(posture_r3(div$allied_share)), coercive_share = I(posture_r3(div$coercive_share)),
      allied_world_share = I(posture_r3(dcol("allied_world_share"))), coercive_world_share = I(posture_r3(dcol("coercive_world_share"))),
      leader = I(div$world_leader), leader_share = I(posture_r3(div$world_leader_share)),
      gap = I(div$aib_gap), gaps = I(div$aib_gaps), source = I(div$capability_source), aib_nodes = I(div$aib_n_nodes),
      partner_demand = I(div$partner_demand), secure_demand = I(div$secure_demand), partner_gaps = I(div$partner_gap_countries),
      member_partner_demand = I(div$partner_demand_members), secure_foreign_demand = I(dcol("secure_foreign_demand")),
      partner_aib_gaps = I(dcol("partner_aib_gaps"))
    ),
    aib_header = list(
      core_members = sum(countries$tier %in% "core"),
      partner_members = sum(countries$tier %in% "partner"),
      allied_members = length(allied_extra),
      members = length(members),
      priority_nodes = sum(priority),
      covered_share = if (any(priority)) round(mean(covered[priority]), 3) else NA_real_,
      unresolved_gaps = sum(priority & div$aib_gap != "none")
    ),
    design = posture_design_dict(x)
  )
}

# The policy design text, once per variant x delivery mode (it is the same for every country with that
# pair): keyed "variant|delivery", the drawer looks a cell's design up here.
posture_design_dict <- function(x) {
  need <- c("posture_variant", "delivery_mode", "fence_posture", "fence_level", "gate_posture", "build_posture", "benchmark", "exit_condition")
  if (!all(need %in% names(x))) return(list())
  d <- unique(x[!is.na(x$posture_variant), need, drop = FALSE])
  d <- d[!duplicated(paste(d$posture_variant, d$delivery_mode)), , drop = FALSE]
  stats::setNames(lapply(seq_len(nrow(d)), function(i) list(
    fence = d$fence_posture[i], fence_level = d$fence_level[i], gate = d$gate_posture[i], build = d$build_posture[i],
    benchmark = d$benchmark[i], exit = d$exit_condition[i]
  )), paste(d$posture_variant, d$delivery_mode, sep = "|"))
}

# The compact decision trace of a cell (decision_engine.R) as a list for the detail document.
posture_trace_steps <- function(trace) {
  if (is.na(trace) || !nzchar(trace)) return(NULL)
  j <- tryCatch(jsonlite::fromJSON(trace, simplifyVector = FALSE), error = function(e) NULL)
  if (is.null(j) || !length(j)) return(NULL)
  j
}

# The recommended mitigation of a Secure node: the first sentence of its build text (the full fence /
# gate / build design is in the core document's design dictionary).
posture_mitigation <- function(build) {
  if (is.null(build) || is.na(build) || !nzchar(build)) return(NULL)
  sub("^(.*?[.])\\s.*$", "\\1", build, perl = TRUE)
}

# The prize note: the world demand growth behind the node prize and the capex trend.
posture_prize_note <- function(r) {
  g <- function(n) if (n %in% names(r) && !is.na(r[[n]])) r[[n]] else NA
  growth <- g("io_growth")
  if (is.na(growth)) return(NULL)
  basis <- c(weo_world_stated = "WEO 2025 STEPS", iea_minerals_stated = "IEA minerals STEPS",
             proxy_deployment = "WEO 2025 STEPS, deployment proxy")[as.character(g("io_growth_basis"))]
  out <- sprintf("World demand %+.0f%% 2024-35 (%s)", 100 * growth, dplyr::coalesce(unname(basis), "IEA"))
  mom <- g("io_investment_momentum")
  if (!is.na(mom)) out <- paste0(out, sprintf("; capex %+.0f%% 2021-22 to 2024-25 (CIM)", 100 * (exp(mom) - 1)))
  if (isTRUE(g("io_node_prize_capped"))) out <- paste0(out, "; capped (declining market)")
  paste0(out, ".")
}

# The observed-policy sources of a cell as an array ("nipo+pams" -> ["nipo", "pams"]; "none" -> NULL).
posture_policy_sources <- function(x) {
  if (is.null(x) || is.na(x) || !nzchar(x)) return(NULL)
  s <- setdiff(trimws(strsplit(x, "[+;]")[[1]]), c("", "none"))
  if (length(s)) I(s) else NULL
}

# Whether NIPO records any protection for a cell: TRUE where the observed stock is above 0, FALSE where it is
# observed and 0, NULL (left out of the document) where NIPO does not observe the cell.
posture_protection_recorded <- function(stock) {
  if (is.null(stock) || length(stock) != 1 || is.na(stock)) return(NULL)
  as.numeric(stock) > 0
}

# The bundle's commit stamp: the short sha, with "-dirty" where `git status --porcelain -- R scripts config`
# printed anything (the code that wrote the bundle is not the commit's). porcelain: its output lines.
posture_commit_stamp <- function(sha, porcelain = character()) {
  if (is.null(sha) || !length(sha) || is.na(sha[1]) || !nzchar(sha[1])) return(NA_character_)
  if (any(nzchar(trimws(porcelain)))) paste0(sha[1], "-dirty") else sha[1]
}

# One country's drawer document (schema 2): per cell, the five questions' evidence. git_commit: the export's
# commit stamp (posture_commit_stamp(); the manifest and core carry the same one), null when unknown.
posture_detail_doc <- function(tbl, iso3, cfg, created, yf_nodes = NULL, git_commit = NA_character_) {
  techs <- unlist(cfg$headline_techs %||% sort(unique(tbl$tech)))
  # the node-level large-yard case the core carries (pass it in when writing many documents)
  if (is.null(yf_nodes) && "large_yard_case" %in% names(tbl)) yf_nodes <- posture_yf_node_rows(tbl[tbl$tech %in% techs, , drop = FALSE])
  x <- tbl[tbl$iso3 == iso3 & !is.na(tbl$strategic_posture) & tbl$tech %in% techs, , drop = FALSE]
  x <- x[order(match(x$tech, techs), match(x$supply_chain, SUPPLY_CHAIN_STAGES)), , drop = FALSE]
  g <- function(r, n) if (n %in% names(r) && length(r[[n]]) && !is.na(r[[n]])) r[[n]] else NULL
  num <- function(r, n) { v <- g(r, n); if (is.null(v)) NULL else signif(as.numeric(v), 3) }
  fam <- function(r, n) {
    v <- num(r, paste0(n, "_pct"))
    if (is.null(v)) v <- num(r, n)
    out <- Filter(Negate(is.null), list(value = v, basis = g(r, paste0(n, "_basis")), scenario = g(r, paste0(n, "_scenario")),
                                        note = g(r, paste0(n, "_note")) %||% g(r, paste0(n, "_measures"))))
    if (is.null(v) && is.null(out$basis)) NULL else out
  }
  # The latest 12 months of trade blended into the cell's import exposure (scripts/26 current_trade): where the
  # measurement came from, its window end (YYYYMM), the weight, China's and the coercive suppliers' import
  # shares in the base year and the latest window, and current_trade_flag. NULL for a cell left on the base year.
  current_trade <- function(r) {
    if (!identical(g(r, "exposure_basis"), "blend")) return(NULL)
    Filter(Negate(is.null), list(
      source = g(r, "exposure_current_source"), window_end = g(r, "exposure_window_end"), weight = num(r, "exposure_weight"),
      china_share_base = num(r, "china_share_base"), china_share_latest = num(r, "china_share_t12m"),
      coercive_share_base = num(r, "coercive_import_share_base"), coercive_share_latest = num(r, "coercive_import_share_t12m"),
      flag = g(r, "current_trade_flag")))
  }
  cp_fams <- c("export_position", "export_position_structural", "production_position", "manufacturing_capacity", "investment_position",
               "innovation_position", "cost_position", "resource_endowment", "deployment_scale")
  cells <- lapply(seq_len(nrow(x)), function(i) {
    r <- x[i, , drop = FALSE]
    dep <- r$supply_chain == "Deployment"
    posture <- r$strategic_posture
    partners <- Filter(Negate(is.null), lapply(1:3, function(k) {
      p <- g(r, paste0("recommended_partner_", k))
      if (is.null(p)) return(NULL)
      list(iso3 = p, capability = num(r, paste0("recommended_partner_", k, "_capability")),
           cp = num(r, paste0("recommended_partner_", k, "_cp")), relationship = num(r, paste0("recommended_partner_", k, "_relationship")),
           diversification = num(r, paste0("recommended_partner_", k, "_diversification")))
    }))
    cpf <- Filter(Negate(is.null), stats::setNames(lapply(cp_fams, function(f) num(r, paste0("cp_", f))), cp_fams))
    # the structural export position only where momentum moved it
    if (!is.null(cpf$export_position_structural) && identical(cpf$export_position_structural, cpf$export_position)) cpf$export_position_structural <- NULL
    need_block <- if (dep) list(
      dn_demand = fam(r, "dn_demand"), dn_policy_gap = fam(r, "dn_policy_gap"), dn_system = fam(r, "dn_system"),
      # the climate-aligned alternative: a World ratio (WEO NZE / Current Policies at 2035, minus 1), NOT a 0-1
      # score; shown only as a labelled alternative, never in the choice
      dn_climate_aligned = if (!is.null(num(r, "dn_climate_aligned"))) Filter(Negate(is.null), list(
        value = num(r, "dn_climate_aligned"), scenario = "climate_aligned", basis = g(r, "dn_climate_aligned_basis"),
        note = "World 2035, Net Zero vs Current Policies", unit = "ratio_vs_current_policies")) else NULL,
      dn_families_observed = num(r, "dn_families_observed"), dn_confidence = g(r, "dn_confidence"),
      deployment_trend = g(r, "deployment_trend"),
      # the deployment case tag and its three cases (deployment_need.R dn_cases(); descriptive, never the choice)
      # the case statuses below carry the basis and the unassessed cases, and the watch reasons the kind of Watch
      # (detail.ts derives them): the posture bundle is at its 2.4 MiB budget (2026-11-17)
      deploy_case = g(r, "deploy_case"),
      # the four cases as one compact string, security;climate;demand;integration (posture_case_string): the
      # percentile x 100 with "*" where it is not material, "na" not assessed, "nm" not measured for the
      # technology, "x" not applicable, empty where absent. A list of objects cost 59 KB gzipped over the
      # 214 drawers; detail.ts reads both forms
      dn_cases = posture_case_string(r),
      # the Deploy priority lenses (deploy_priority.R) as one compact string: security;demand;climate, each s strong,
      # w weak or na, then the climate basis after a colon (categorical only: no BNEF value is exported)
      deploy_lenses = posture_lens_string(r)
    ) else list(
      import_dependence = num(r, "sn_import_dependence"), import_hhi = num(r, "sn_supplier_concentration"),
      china_bloc = num(r, "sn_risky_supplier_exposure"), trusted_alternatives = num(r, "sn_trusted_alternatives"),
      self_supplied = if (isTRUE(g(r, "sn_self_supplied"))) TRUE else NULL,
      top_supplier = g(r, "top_supplier_iso3"), top_supplier_share = num(r, "top_supplier_share"),
      china_share = num(r, "china_share"), opposite_bloc_share = num(r, "opposite_bloc_share"), imports_to_gdp = num(r, "imports_to_gdp"),
      trusted_share = num(r, "trusted_world_share"), coercive_top = g(r, "coercive_top_iso3"),
      coercive_top_share = num(r, "coercive_top_share"), coercive_import_share = num(r, "coercive_import_share"),
      substitutability = g(r, "substitutability"), reconstitution_time = g(r, "reconstitution_time"),
      stockpile = if (identical(g(r, "stockpile"), "Unknown")) NULL else g(r, "stockpile"),
      systemic_essentiality = g(r, "systemic_essentiality"), operational_control = g(r, "digitally_active"),
      current_trade = current_trade(r)
    )
    # the strategic-value families that do not depend on the country (commons, option, cap) are in the core's
    # yf_nodes; the detail keeps what does: the value the choice read and the market prize
    prize <- if (dep) NULL else Filter(Negate(is.null), list(
      value = num(r, posture_prize_col(r)), measure = g(r, "prize_measure"),
      market = if ("choice_prize" %in% names(r)) num(r, "industrial_opportunity") else NULL,
      node_prize = num(r, "io_node_prize"),
      investment_momentum = num(r, "io_investment_momentum_pct"), home_market = num(r, "io_home_market"),
      home_market_basis = g(r, "io_home_market_basis"), maturity = num(r, "io_maturity"),
      basis = g(r, "io_basis"), outlook = g(r, "io_outlook"), note = posture_prize_note(r)
    ))
    pol <- Filter(Negate(is.null), list(
      priority = num(r, "policy_priority_percentile"), support = num(r, "policy_support_priority"),
      protection = if (dep) num(r, "deployment_localisation_priority") else num(r, "policy_protection_priority"),
      # NIPO's observed protection stock above 0 (at Deployment the localisation stock, where the table has one)
      protection_recorded = posture_protection_recorded(if (dep) g(r, "deployment_localisation_stock") else g(r, "policy_protection_stock")),
      momentum = num(r, "policy_momentum"), alignment = g(r, "policy_alignment"),
      alignment_confidence = g(r, "policy_alignment_confidence"), flag = g(r, "policy_alignment_flag"),
      # the policy sources as a list (the engine writes "nipo+pams" / "pams" / "none"); I() keeps one item an array
      sources = posture_policy_sources(g(r, "policy_priority_sources")), n_sources = num(r, "pp_n_sources")
    ))
    out <- c(list(
      tech = r$tech, stage = r$supply_chain, posture = posture, variant = g(r, "posture_variant"),
      mode = g(r, "compete_mode"), deploy_mode = g(r, "deploy_mode"), confidence = g(r, "posture_confidence"),
      # the postures the evidence allows, only where there is more than one
      possible = if (grepl("|", dplyr::coalesce(g(r, "posture_possible"), ""), fixed = TRUE)) g(r, "posture_possible") else NULL,
      pivotal = g(r, "pivotal_inputs"),
      # the other choices the evidence allows, only where there are any (a borderline or an unknown pathway)
      choice_possible = if (grepl("|", dplyr::coalesce(g(r, "choice_possible"), ""), fixed = TRUE)) g(r, "choice_possible") else NULL,
      delivery = g(r, "delivery_mode"), security_rationale = g(r, "security_rationale"),
      security_routes = if (identical(posture, "secure")) g(r, "security_routes_met") else NULL,
      mitigation = if (identical(posture, "secure")) posture_mitigation(g(r, "build_posture")) else NULL,
      not_assessed_reason = if (identical(posture, "not_assessed")) g(r, "choice_reason") else NULL,
      need = if (dep) num(r, "deployment_need") else num(r, "supply_chain_need")),
      need_block,
      list(
        prize = if (length(prize)) prize else NULL,
        cp = num(r, "cp_contender_pct"),
        home_share = num(r, "home_share_exposure") %||% num(r, "home_share"), cp_families = if (length(cpf)) cpf else NULL,
        pathway_credible = if (dep) NULL else g(r, "pathway_credible"), pathway_basis = if (dep) NULL else g(r, "pathway_basis"),
        borderline = g(r, "decision_borderline"), consistency_flag = g(r, "consistency_flag"),
        trace = posture_trace_steps(g(r, "decision_trace") %||% NA_character_),
        policy = if (length(pol)) pol else NULL,
        partners = if (length(partners)) partners else NULL,
        partner_gap = g(r, "partner_gap"), partner_gap_reasons = g(r, "partner_gap_reasons"), partner_aib_status = g(r, "partner_aib_status"),
        partner_reason = g(r, "partner_reason"), partner_evidence = g(r, "partner_evidence_quality"),
        partner_source = g(r, "partner_capability_source"),
        trade = Filter(Negate(is.null), list(
          benchmark_source = g(r, "trade_benchmark_source"),
          benchmark_share = num(r, "trade_benchmark_share"), benchmark_rca = num(r, "trade_benchmark_rca"),
          benchmark_exports = num(r, "trade_benchmark_exports"),
          momentum_quality = g(r, "trade_momentum_quality"), momentum_raw = num(r, "trade_momentum_raw"),
          momentum_specialization = num(r, "trade_momentum_specialization"), momentum_score = num(r, "trade_momentum_score"),
          months_observed = num(r, "trade_months_observed"), exports_current = num(r, "trade_exports_current"),
          exports_previous = num(r, "trade_exports_previous")
        )),
        watch_reasons = g(r, "watch_reasons"),
        reason = if (identical(posture, "not_assessed")) NULL else g(r, "choice_reason"),
        # the large-yard case only where this country's differs from the node's (core yf_nodes; 2 of 55 nodes),
        # with its reason only when undecided; the yards: the roll-up is the core's yd and the cell's own yard
        # follows from its choice, so the detail keeps the fence scope (when not the layer alone) and the
        # compact child layers
        large_yard = if (dep) NULL else {
          nd <- yf_nodes[[paste(r$tech, r$supply_chain, "stage", sep = "|")]]
          same <- !is.null(nd) && identical(as.logical(g(r, "large_yard_case") %||% NA), as.logical(nd$large_yard_case)) &&
            identical(as.character(g(r, "large_yard_signals") %||% NA), as.character(nd$large_yard_signals))
          ly <- if (same) list() else Filter(Negate(is.null), list(
            case = g(r, "large_yard_case"), n = num(r, "large_yard_n"), s = posture_ly_index(g(r, "large_yard_signals")),
            u = posture_ly_index(g(r, "large_yard_unknown")),
            floor = if (isTRUE(g(r, "large_yard_floor"))) TRUE else NULL,
            reason = if (is.null(g(r, "large_yard_case"))) g(r, "large_yard_reason") else NULL))
          if (length(ly)) ly else NULL
        },
        yard_fence_scope = if (isTRUE(g(r, "yard_fence_scope") %in% c("extends_to_hardware", "unclear"))) g(r, "yard_fence_scope") else NULL,
        yard_children = posture_yard_children(g(r, "yard_children"))
      )
    )
    if (!length(out$trade)) out$trade <- NULL
    Filter(Negate(is.null), out)
  })
  list(schema = POSTURE_SCHEMA, schema_version = POSTURE_SCHEMA_VERSION, created = created, git_commit = git_commit,
       iso3 = iso3, country = x$Country[1], cells = cells)
}
