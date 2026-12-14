# AIB Explorer policy module (pilot sandbox): join the policy-strength cells of every country set to the strategic
# goals of the Country module (posture core) and the AIB module (candidate-compact roles), and turn each goal into a
# required policy level (config/policy_module/goal_lenses.yml). Pure: inputs are parsed JSON / data frames, outputs
# are data frames and a bundle list. IO in scripts/46_build_policy_module.R.
#
#   pmod_decode_posture(core)                         posture core (columnar, schema 2) -> one row per node
#   pmod_aib_roles(compacts, nodes, crosswalk, lenses) compact roles placed on headline technology x stage
#   pmod_required(cells, posture, roles, lenses)      cells + goal fields + required level per lens
#   pmod_bundle(cells, roles, sets, lenses, meta)     the dashboard bundle (lists; arrays wrapped in I())

PMOD_STAGES <- c("Extraction", "Refining", "Components", "Assembly", "Deployment", "Recovery")

pmod_nz <- function(x) if (is.null(x)) NA else x

pmod_decode_posture <- function(core) {
  cl <- core$cells
  col <- function(k) { v <- cl[[k]]; if (is.null(v)) rep(NA, length(cl$c)) else unlist(lapply(v, pmod_nz)) }
  iso <- unlist(core$countries$iso3); techs <- unlist(core$meta$techs); stages <- unlist(core$meta$stages)
  p <- col("p"); m <- col("m"); dm <- col("dm")
  verb <- ifelse(p == "S", "secure", ifelse(p == "C", m, ifelse(p == "D", dm, NA_character_)))
  data.frame(iso3 = iso[col("c") + 1], tech = techs[col("t") + 1], stage = stages[col("s") + 1], posture = p, verb = verb,
             posture_need = as.numeric(col("need")), prize = as.numeric(col("prize")), alignment = col("al"),
             alignment_confidence = col("alc"), posture_confidence = col("conf"), yard = col("yd"), stringsAsFactors = FALSE)
}

pmod_role_class <- function(role, lenses) {
  rc <- pmod_lens(lenses, "aib_role")$role_classes
  for (k in names(rc)) if (role %in% unlist(rc[[k]])) return(k)
  "none"
}

pmod_lens <- function(lenses, id) Filter(function(l) identical(l$id, id), lenses$lenses)[[1]]

pmod_aib_roles <- function(compacts, nodes, crosswalk, lenses) {
  node_of <- setNames(nodes, vapply(nodes, `[[`, character(1), "id"))
  xw <- setNames(strsplit(ifelse(is.na(crosswalk$osi_techs), "", crosswalk$osi_techs), ";", fixed = TRUE), crosswalk$aib_technology)
  out <- list()
  for (cp in compacts) {
    places <- do.call(rbind, c(list(data.frame(tech = character(), stage = character(), stringsAsFactors = FALSE)), lapply(unlist(cp$nodes), function(nid) {
      n <- node_of[[nid]]; if (is.null(n)) return(NULL)
      t <- unique(unlist(lapply(unlist(n$techs), function(a) xw[[a]] %||% character(0))))
      t <- t[nzchar(t)]
      if (length(t)) data.frame(tech = t, stage = n$stage, stringsAsFactors = FALSE) else NULL
    })))
    places <- unique(places)
    if (!nrow(places)) next
    for (r in cp$roles) {
      cls <- pmod_role_class(r$role, lenses)
      at <- if (cls == "demand") unique(data.frame(tech = places$tech, stage = "Deployment", stringsAsFactors = FALSE)) else places
      out[[length(out) + 1]] <- data.frame(iso3 = r$iso3, tech = at$tech, stage = at$stage, compact = cp$id, compact_name = cp$name,
                                           role = r$role, role_class = cls, member = isTRUE(r$member), tier = r$tier %||% NA_character_,
                                           stringsAsFactors = FALSE)
    }
  }
  if (!length(out)) return(data.frame(iso3 = character(), tech = character(), stage = character(), compact = character(), compact_name = character(),
                                      role = character(), role_class = character(), member = logical(), tier = character()))
  unique(do.call(rbind, out))
}

pmod_need_required <- function(need, lens) {
  if (is.na(need)) return(NA_real_)
  for (b in lens$bands) if (need >= as.numeric(b$min)) return(as.numeric(b$required))
  NA_real_
}

pmod_required <- function(cells, posture, roles, lenses) {
  key <- function(d) paste(d$iso3, d$tech, d$stage, sep = "|")
  cells$iso3 <- cells$country
  pos <- posture[match(key(cells), key(posture)), c("posture", "verb", "posture_need", "prize", "alignment", "alignment_confidence", "posture_confidence", "yard")]
  cells <- cbind(cells, pos)
  ln <- pmod_lens(lenses, "need"); lc <- pmod_lens(lenses, "choice"); lr <- pmod_lens(lenses, "aib_role")
  cells$required_need <- vapply(cells$posture_need, pmod_need_required, numeric(1), lens = ln)
  cells$required_choice <- vapply(cells$verb, function(v) if (is.na(v) || is.null(lc$required[[v]])) NA_real_ else as.numeric(lc$required[[v]]), numeric(1))
  cells$required_competitiveness <- ifelse(cells$stage %in% PMOD_STAGES[1:4], as.numeric(cells$required_strength), NA_real_)
  rk <- key(roles)
  cells$required_aib_role <- vapply(key(cells), function(k) {
    cl <- roles$role_class[rk == k & roles$role_class != "none"]
    if (!length(cl)) NA_real_ else max(vapply(cl, function(x) as.numeric(lr$required[[x]]), numeric(1)))
  }, numeric(1), USE.NAMES = FALSE)
  cells$n_aib_roles <- vapply(key(cells), function(k) sum(rk == k), integer(1), USE.NAMES = FALSE)
  cells
}

pmod_arr <- function(x) I(if (is.null(x)) character(0) else x)

pmod_bundle <- function(cells, roles, sets, lenses, meta, top) {
  num <- function(x) ifelse(is.na(x), NA, round(as.numeric(x), 2))
  rk <- paste(roles$iso3, roles$tech, roles$stage, sep = "|")
  rows <- lapply(seq_len(nrow(cells)), function(i) {
    c <- cells[i, ]; k <- paste(c$iso3, c$tech, c$stage, sep = "|")
    rr <- roles[rk == k, , drop = FALSE]
    list(iso3 = c$iso3, tech = c$tech, stage = c$stage, set = c$set,
         strength = num(c$strength), strength_lower = num(c$strength_lower), strength_upper = num(c$strength_upper),
         intensity = num(c$intensity), support_pattern = c$support_pattern, n_records = as.integer(c$n_records),
         display_status = c$display_status, confidence = c$confidence, maturity = c$maturity,
         competitive_position = if (is.na(c$competitive_position) || !nzchar(c$competitive_position)) NA else c$competitive_position,
         demand_base = if (is.na(c$demand_base) || !nzchar(c$demand_base)) NA else c$demand_base,
         choice_scored = c$aib_choice, competitiveness_class = c$competitiveness_class,
         posture = c$posture, verb = c$verb, posture_need = num(c$posture_need), prize = num(c$prize), alignment = c$alignment,
         alignment_confidence = c$alignment_confidence, yard = c$yard,
         required = list(need = num(c$required_need), choice = num(c$required_choice), competitiveness = num(c$required_competitiveness),
                         aib_role = num(c$required_aib_role)),
         roles = I(lapply(seq_len(nrow(rr)), function(j) as.list(rr[j, c("compact", "compact_name", "role", "role_class", "member", "tier")]))),
         top = I(top[[k]] %||% list()))
  })
  list(schema = "osi-policy-module", schema_version = 1L, module_version = lenses$module_version, created = meta$created,
       sources = meta$sources, stages = pmod_arr(PMOD_STAGES), techs = pmod_arr(sort(unique(cells$tech))),
       lenses = lenses$lenses, classes = lenses$classes, measures = lenses$measures,
       countries = I(sets), cells = I(rows))
}

`%||%` <- function(a, b) if (is.null(a)) b else a
