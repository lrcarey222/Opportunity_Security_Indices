# Industrial Capability Space, Output J3 (anchor role): "option value" of the auto pilot's capabilities.
# For each non-auto technology mapped onto the registry (an activity-id prefix such as GRD-, BES-, ROB-), how
# many of its requirements use a capability that a US auto pilot activity (ACT-*) already requires.
# Pure functions; no IO. Descriptive counts only: no weights, no composite score. Overlap means the same
# registry capability is named on both sides; it says nothing about whether US auto firms or workers could
# actually supply the other technology (feasibility), or at what cost.

# Null default (base R >= 4.4 has it; defined here for older R).
if (!exists("%||%")) `%||%` <- function(a, b) if (is.null(a)) b else a

# Technology prefix of an activity id ("BES-01" -> "BES").
cs_activity_prefix <- function(activity_id) sub("-.*$", "", activity_id)

# The exclusive option-value classes, strongest overlap first.
cs_option_value_classes <- function() {
  c("auto_anchored_essential", "same_capability", "same_base_capability", "not_in_auto")
}

# unmapped_requirements of parsed mapping files -> data.frame.
#   maps: named list of parsed mapping YAMLs (names = file labels). A file WITHOUT an unmapped_requirements key
#   is recorded as unmapped_recorded = FALSE (unknown, not zero); a file with an empty list records zero.
# Returns list(rows = one row per unmapped requirement, recorded = one row per file and technology prefix).
cs_option_value_unmapped <- function(maps) {
  rows <- list(); rec <- list()
  for (nm in names(maps)) {
    y <- maps[[nm]]
    prefixes <- unique(cs_activity_prefix(vapply(y$activities, function(a) a$id, character(1))))
    has_key <- "unmapped_requirements" %in% names(y)
    for (px in prefixes) rec[[length(rec) + 1]] <- data.frame(file = nm, technology = px, unmapped_recorded = has_key,
                                                              stringsAsFactors = FALSE)
    for (u in y$unmapped_requirements) {
      rows[[length(rows) + 1]] <- data.frame(
        file = nm, technology = cs_activity_prefix(u$activity), activity_id = u$activity, need = u$need,
        nearest_existing_cap = u$nearest_existing_cap %||% NA_character_,
        why_not_covered = u$why_not_covered %||% NA_character_, stringsAsFactors = FALSE)
    }
  }
  empty <- data.frame(file = character(0), technology = character(0), activity_id = character(0), need = character(0),
                      nearest_existing_cap = character(0), why_not_covered = character(0), stringsAsFactors = FALSE)
  list(rows = if (length(rows)) do.call(rbind, rows) else empty,
       recorded = if (length(rec)) do.call(rbind, rec) else data.frame(file = character(0), technology = character(0),
                                                                        unmapped_recorded = logical(0)))
}

# Classify every requirement of every non-auto technology against the auto pilot.
#   apps: data.frame(activity_id, capability_id, essentiality, ...) as compiled by cs_compile_activities
#         (optional columns confidence, basis, ice_ev_relation are carried through).
#   auto_prefix: activity-id prefix of the auto pilot.
# Classes (exclusive, first match wins):
#   auto_anchored_essential  the exact capability id is required by >= 1 auto activity AND essential to >= 1
#   same_capability          the exact id is required by auto activities, but nowhere essential
#   same_base_capability     only its base capability is (cs_base_capability; e.g. the extension needs
#                            CAP-DES-003-grid-inverter and auto needs CAP-DES-003-ev-traction-inverter)
#   not_in_auto              neither the id nor its base is required by any auto activity
# Reuses cs_capability_reuse (cs_extend.R) on auto + one technology at a time, so other extensions never count
# as "already required".
cs_option_value_requirements <- function(apps, auto_prefix = "ACT") {
  apps <- as.data.frame(apps, stringsAsFactors = FALSE)
  apps$technology <- cs_activity_prefix(apps$activity_id)
  auto <- apps[apps$technology == auto_prefix, ]
  techs <- sort(setdiff(unique(apps$technology), auto_prefix))
  ess_auto <- auto[auto$essentiality == "essential", ]
  out <- lapply(techs, function(tx) {
    sub <- apps[apps$technology %in% c(auto_prefix, tx), ]
    r <- cs_capability_reuse(sub, prefix = paste0(tx, "-"))
    if (is.null(r) || !nrow(r)) return(NULL)
    r$technology <- tx
    ess_ids <- lapply(r$capability_id, function(id) sort(unique(ess_auto$activity_id[ess_auto$capability_id == id])))
    r$n_auto_essential <- lengths(ess_ids)
    r$auto_essential_in <- vapply(ess_ids, paste, character(1), collapse = ";")
    base_ess <- lapply(r$base_capability, function(b) sort(unique(ess_auto$activity_id[cs_base_capability(ess_auto$capability_id) == b])))
    r$n_auto_base_essential <- lengths(base_ess)
    if ("ice_ev_relation" %in% names(auto)) {
      r$auto_ice_ev_relations <- vapply(r$capability_id, function(id) {
        v <- sort(unique(auto$ice_ev_relation[auto$capability_id == id])); if (length(v)) paste(v, collapse = ";") else NA_character_
      }, character(1))
    }
    r$option_value_class <- ifelse(r$reuse == "same_capability" & r$n_auto_essential > 0, "auto_anchored_essential",
                            ifelse(r$reuse == "same_capability", "same_capability",
                            ifelse(r$reuse == "same_base_capability", "same_base_capability", "not_in_auto")))
    key <- paste(sub$activity_id, sub$capability_id)
    for (col in intersect(c("confidence", "basis", "ice_ev_relation"), names(sub))) {
      r[[paste0("mapping_", col)]] <- sub[[col]][match(paste(r$activity_id, r$capability_id), key)]
    }
    r
  })
  out <- do.call(rbind, out)
  if (is.null(out)) return(NULL)
  names(out)[names(out) == "n_pilot_same"] <- "n_auto_same"
  names(out)[names(out) == "pilot_same"] <- "auto_same_in"
  names(out)[names(out) == "n_pilot_base_only"] <- "n_auto_base_only"
  names(out)[names(out) == "pilot_base_only"] <- "auto_base_only_in"
  out$reuse <- NULL
  front <- c("technology", "activity_id", "capability_id", "base_capability", "essentiality", "option_value_class",
             "n_auto_same", "auto_same_in", "n_auto_essential", "auto_essential_in", "n_auto_base_only",
             "auto_base_only_in", "n_auto_base_essential")
  out <- out[, c(front, setdiff(names(out), front))]
  rownames(out) <- NULL
  out[order(out$technology, out$activity_id, match(out$option_value_class, cs_option_value_classes()), out$capability_id), ]
}

# Per-technology counts and shares, side by side. No composite.
#   req: output of cs_option_value_requirements
#   unmapped: cs_option_value_unmapped(...) (list(rows, recorded)) or NULL
# Two denominators are reported and named: share_of_mapped_* divides by mapped requirements; share_of_listed_*
# divides by mapped + unmapped requirements, and is NA where the file records no unmapped list (unknown).
cs_option_value_by_technology <- function(req, unmapped = NULL) {
  cls <- cs_option_value_classes()
  techs <- sort(unique(req$technology))
  rows <- lapply(techs, function(tx) {
    r <- req[req$technology == tx, ]
    e <- r[r$essentiality == "essential", ]
    rec <- if (is.null(unmapped)) NA else unmapped$recorded$unmapped_recorded[match(tx, unmapped$recorded$technology)]
    n_un <- if (isTRUE(rec)) sum(unmapped$rows$technology == tx) else NA_integer_
    d <- data.frame(technology = tx, n_activities = length(unique(r$activity_id)), n_requirements = nrow(r),
                    n_essential_requirements = nrow(e), n_distinct_capabilities = length(unique(r$capability_id)),
                    stringsAsFactors = FALSE)
    for (k in cls) d[[paste0("n_", k)]] <- sum(r$option_value_class == k)
    for (k in cls) d[[paste0("n_essential_", k)]] <- sum(e$option_value_class == k)
    d$unmapped_recorded <- rec
    d$n_unmapped <- n_un
    d$n_requirements_listed <- if (is.na(n_un)) NA_integer_ else nrow(r) + n_un
    for (k in cls) d[[paste0("share_of_mapped_", k)]] <- if (nrow(r)) sum(r$option_value_class == k) / nrow(r) else NA_real_
    d$share_of_mapped_in_auto_any <- if (nrow(r)) sum(r$option_value_class != "not_in_auto") / nrow(r) else NA_real_
    for (k in cls) d[[paste0("share_of_listed_", k)]] <- if (is.na(n_un) || !d$n_requirements_listed) NA_real_ else sum(r$option_value_class == k) / d$n_requirements_listed
    d$share_of_listed_unmapped <- if (is.na(n_un) || !d$n_requirements_listed) NA_real_ else n_un / d$n_requirements_listed
    if ("mapping_confidence" %in% names(r)) d$n_low_confidence_mappings <- sum(r$mapping_confidence == "low", na.rm = TRUE)
    d
  })
  do.call(rbind, rows)
}
