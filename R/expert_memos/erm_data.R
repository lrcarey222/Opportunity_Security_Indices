# Expert review memos: tidy tables from the Explorer's shipped bundles (pure; no IO).
#
# Inputs are the decoded bundles that scripts/83_build_expert_review_memos.R reads from dashboard/public/data:
# posture-core (list from JSON), posture-detail-<ISO3> (list per economy), the sector bundle (decoded OSB
# objects of sector-meta and sector-facts), the AIB compacts bundle and the review robustness bundle. Every
# function returns plain data frames; nothing here reads files or the clock.

ERM_STAGES <- c("Extraction", "Refining", "Components", "Assembly", "Deployment", "Recovery")

ERM_CHOICE_LEVELS <- c("Secure", "Preserve", "Catch Up", "Partner", "High deployment priority",
                       "Medium deployment priority", "Low deployment priority", "Watch", "Not assessed")

ERM_YARD_LABELS <- c(S = "Small", M = "Medium", L = "Large", SM = "Mixed Small/Medium", ML = "Mixed Medium/Large",
                     SL = "Mixed Small/Large", SML = "Mixed Small/Medium/Large")

ERM_ROBUST_LABELS <- c(S = "stable", N = "sensitive", F = "fragile", X = "not testable")

erm_slug <- function(x) gsub("[^a-z0-9]+", "-", tolower(x))

erm_null <- function(x, d = NA) if (is.null(x) || !length(x)) d else x

erm_vec <- function(x, na = NA) {
  vapply(x, function(e) if (is.null(e) || !length(e)) na else e, FUN.VALUE = na, USE.NAMES = FALSE)
}

# The choice label of a posture-core cell from its posture code `p`, variant `v` and deployment mode `dm`.
erm_choice_label <- function(p, v, dm) {
  out <- rep("Not assessed", length(p))
  out[p %in% "S"] <- "Secure"
  out[p %in% "C" & v %in% "compete_preserve"] <- "Preserve"
  out[p %in% "C" & v %in% "compete_catch_up"] <- "Catch Up"
  out[p %in% "C" & v %in% "compete_partner"] <- "Partner"
  out[p %in% "D" & dm %in% "deploy_high"] <- "High deployment priority"
  out[p %in% "D" & dm %in% "deploy_medium"] <- "Medium deployment priority"
  out[p %in% "D" & dm %in% "deploy_low"] <- "Low deployment priority"
  out[p %in% "D" & dm %in% "watch"] <- "Watch"
  out
}

# One row per economy x technology x stage (posture-core cells), with readable labels and the robustness class.
erm_cells <- function(core, robustness = NULL) {
  cl <- core$cells
  techs <- unlist(core$meta$techs)
  stages <- unlist(core$meta$stages)
  ci <- erm_vec(cl$c, NA_integer_) + 1L
  ti <- erm_vec(cl$t, NA_integer_) + 1L
  si <- erm_vec(cl$s, NA_integer_) + 1L
  ch <- function(x) erm_vec(x, NA_character_)
  num <- function(x) erm_vec(x, NA_real_)
  out <- data.frame(
    iso3 = unlist(core$countries$iso3)[ci], country = unlist(core$countries$name)[ci],
    tier = unlist(core$countries$tier)[ci], tech = techs[ti], stage = stages[si],
    p = ch(cl$p), variant = ch(cl$v), dm = ch(cl$dm), need = num(cl$need), siv = num(cl$prize), cp = num(cl$cp),
    share = num(cl$share), yard_code = ch(cl$yd), conf = ch(cl$conf), evidence = ch(cl$ev), alignment = ch(cl$al),
    flag = ch(cl$fl), binding = ch(cl$bd), stringsAsFactors = FALSE)
  out$choice <- erm_choice_label(out$p, out$variant, out$dm)
  out$yard <- unname(ERM_YARD_LABELS[out$yard_code])
  out$step <- vapply(paste(out$tech, out$stage, sep = "|"), function(k) erm_null(core$meta$phrases[[k]], NA_character_), "")
  out$robust <- NA_character_
  if (!is.null(robustness)) {
    rt <- unlist(robustness$posture$techs)
    rs <- unlist(robustness$posture$stages)
    idx <- (match(out$tech, rt) - 1L) * length(rs) + match(out$stage, rs)
    codes <- robustness$posture$cells
    s <- vapply(out$iso3, function(i) erm_null(codes[[i]], NA_character_), "")
    out$robust <- unname(ERM_ROBUST_LABELS[substr(s, idx, idx)])
  }
  out
}

# Named layers (yard units inside a step) of one economy from its posture-detail bundle.
erm_layers <- function(detail, core) {
  yk <- unlist(core$meta$yf_nodes$key)
  yl <- erm_vec(core$meta$yf_nodes$label, NA_character_)
  rows <- list()
  for (c in detail$cells) {
    for (y in c$yard_children %||% list()) {
      key <- paste(c$tech, c$stage, y$layer_id, sep = "|")
      rows[[length(rows) + 1]] <- data.frame(
        iso3 = detail$iso3, tech = c$tech, stage = c$stage, layer_id = y$layer_id,
        label = yl[match(key, yk)],
        choice = unname(c(secure = "Secure", preserve = "Preserve", catch_up = "Catch Up", partner = "Partner",
                          watch = "Watch", not_assessed = "Not assessed")[erm_null(y$choice, "not_assessed")]),
        yard = c(small = "Small", medium = "Medium", large = "Large")[[erm_null(y$yard, "large")]],
        stringsAsFactors = FALSE)
    }
  }
  if (!length(rows)) return(data.frame(iso3 = character(), tech = character(), stage = character(), layer_id = character(),
                                       label = character(), choice = character(), yard = character()))
  do.call(rbind, rows)
}

`%||%` <- function(a, b) if (is.null(a)) b else a

# The drivers of one economy's cells (posture-detail): supplier structure, prize note, policy and partners.
erm_detail <- function(detail) {
  g <- function(x, ...) { for (k in c(...)) { if (is.null(x)) return(NA); x <- x[[k]] }; if (is.null(x) || !length(x)) NA else x }
  rows <- lapply(detail$cells, function(c) {
    pn <- vapply(c$partners %||% list(), function(p) p$iso3, "")
    data.frame(
      iso3 = detail$iso3, tech = c$tech, stage = c$stage, reason = g(c, "reason"),
      security_rationale = g(c, "security_rationale"), mitigation = g(c, "mitigation"),
      import_dependence = as.numeric(g(c, "import_dependence")), top_supplier = g(c, "top_supplier"),
      top_supplier_share = as.numeric(g(c, "top_supplier_share")), china_import_share = as.numeric(g(c, "china_share")),
      coercive_top = g(c, "coercive_top"), coercive_world_share = as.numeric(g(c, "coercive_top_share")),
      trusted_world_share = as.numeric(g(c, "trusted_share")), substitutability = g(c, "substitutability"),
      reconstitution = g(c, "reconstitution_time"), essentiality = g(c, "systemic_essentiality"),
      operational_control = g(c, "operational_control"), home_share = as.numeric(g(c, "home_share")),
      prize_note = g(c, "prize", "note"), prize_outlook = g(c, "prize", "outlook"), market = as.numeric(g(c, "prize", "market")),
      policy_priority = as.numeric(g(c, "policy", "priority")), policy_support = as.numeric(g(c, "policy", "support")),
      policy_protection = as.numeric(g(c, "policy", "protection")), policy_alignment = g(c, "policy", "alignment"),
      policy_flag = g(c, "policy", "flag"), pathway = g(c, "pathway_credible"), pathway_basis = g(c, "pathway_basis"),
      partners = paste(pn, collapse = ";"), partner_reason = g(c, "partner_reason"), partner_evidence = g(c, "partner_evidence"),
      partner_aib_status = g(c, "partner_aib_status"), benchmark_share = as.numeric(g(c, "trade", "benchmark_share")),
      benchmark_rca = as.numeric(g(c, "trade", "benchmark_rca")), benchmark_exports = as.numeric(g(c, "trade", "benchmark_exports")),
      exports_current = as.numeric(g(c, "trade", "exports_current")), exports_previous = as.numeric(g(c, "trade", "exports_previous")),
      stringsAsFactors = FALSE)
  })
  do.call(rbind, rows)
}

# The allied division of labour per technology x stage (posture-core division).
erm_division <- function(core) {
  d <- core$division
  techs <- unlist(core$meta$techs)
  stages <- unlist(core$meta$stages)
  ch <- function(x) erm_vec(x, NA_character_)
  num <- function(x) erm_vec(x, NA_real_)
  data.frame(tech = techs[erm_vec(d$t, NA_integer_) + 1L], stage = stages[erm_vec(d$s, NA_integer_) + 1L],
             primary = ch(d$primary), primary_share = num(d$primary_share), backup_1 = ch(d$backup_1),
             backup_1_share = num(d$backup_1_share), backup_2 = ch(d$backup_2), backup_2_share = num(d$backup_2_share),
             redundancy = num(d$redundancy), allied_share = num(d$allied_share), coercive_share = num(d$coercive_share),
             allied_world_share = num(d$allied_world_share), coercive_world_share = num(d$coercive_world_share),
             leader = ch(d$leader), leader_share = num(d$leader_share), gap = ch(d$gap), source = ch(d$source),
             stringsAsFactors = FALSE)
}

# Sector bundle: the concentration summary with readable item, measure and lead-economy codes.
erm_sector_summary <- function(meta) {
  s <- as.data.frame(meta$summary)
  it <- as.data.frame(meta$dims$items)
  v <- as.data.frame(meta$dict$vars)
  g <- as.data.frame(meta$dims$geo)
  s$item <- it$slug[s$item + 1L]
  s$var <- v$id[s$var + 1L]
  s$top1 <- g$code[s$top1_geo + 1L]
  s$top1_geo <- NULL
  s
}

# Sector bundle: per-economy observations, restricted to the given items (slugs) and measures.
erm_sector_obs <- function(meta, facts, items = NULL, vars = NULL) {
  o <- as.data.frame(facts$facts$obs)
  it <- as.data.frame(meta$dims$items)
  v <- as.data.frame(meta$dict$vars)
  g <- as.data.frame(meta$dims$geo)
  o$item <- it$slug[o$item + 1L]
  o$var <- v$id[o$var + 1L]
  o$geo <- g$code[o$geo + 1L]
  if (!is.null(items)) o <- o[o$item %in% items, , drop = FALSE]
  if (!is.null(vars)) o <- o[o$var %in% vars, , drop = FALSE]
  o
}

erm_sector_world <- function(meta, facts) {
  w <- as.data.frame(facts$facts$world)
  it <- as.data.frame(meta$dims$items)
  v <- as.data.frame(meta$dict$vars)
  w$item <- it$slug[w$item + 1L]
  w$var <- v$id[w$var + 1L]
  w
}

# AIB nodes and strategic-compact roles.
erm_aib_nodes <- function(aib) {
  rows <- lapply(aib$nodes, function(n) data.frame(
    id = n$id, label = n$label, techs = paste(unlist(n$techs), collapse = ";"), stage = erm_null(n$stage, NA_character_),
    cls = erm_null(n$cls, NA_character_), reason = erm_null(n$reason, NA_character_),
    warning = erm_null(n$warning, NA_character_), stringsAsFactors = FALSE))
  do.call(rbind, rows)
}

erm_compact_roles <- function(aib) {
  rows <- lapply(aib$strategic$compactRoles, function(r) data.frame(
    compact = r$compact, iso3 = r$iso3, allied = isTRUE(r$allied), role = erm_null(r$role, NA_character_),
    functions = paste(unlist(r$functions), collapse = "; "), stringsAsFactors = FALSE))
  out <- do.call(rbind, rows)
  nm <- vapply(aib$strategic$compacts, function(c) c$name, "")
  names(nm) <- vapply(aib$strategic$compacts, function(c) c$id, "")
  out$compact_name <- unname(nm[out$compact])
  out
}
