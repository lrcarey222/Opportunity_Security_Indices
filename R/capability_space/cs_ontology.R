# Industrial Capability Space: compile the curated ontology and mappings into relational tables (pure).
# Inputs are parsed YAML lists (families.yml, capabilities.yml, pilot_activities.yml, application_domains.yml).

cs_chr <- function(x) if (is.null(x) || length(x) == 0) NA_character_ else as.character(x)[1]

cs_compile_capabilities <- function(families, capabilities) {
  fam <- families$families
  fam_rows <- lapply(fam, function(f) data.frame(
    capability_id = f$id, level = "family", name = f$name, definition = trimws(f$definition),
    parent_id = NA_character_, family_id = f$id,
    knowledge_skills = NA_character_, equipment_assets = NA_character_, processes = NA_character_,
    applications = NA_character_, transferability_evidence = NA_character_, transferability_status = NA_character_,
    granularity_note = paste("Lineage:", cs_collapse(unlist(f$lineage))),
    references = cs_collapse(unlist(f$lineage)), status = "draft", stringsAsFactors = FALSE))
  cap_rows <- list(); man_rows <- list()
  for (c in capabilities$capabilities) {
    cap_rows[[length(cap_rows) + 1]] <- data.frame(
      capability_id = c$id, level = "capability", name = c$name, definition = trimws(c$definition),
      parent_id = c$family, family_id = c$family,
      knowledge_skills = cs_collapse(c(unlist(c$knowledge), unlist(c$skills))),
      equipment_assets = cs_collapse(unlist(c$equipment)), processes = cs_collapse(unlist(c$processes)),
      applications = cs_collapse(unlist(c$applications)),
      transferability_evidence = cs_chr(c$transferability$note),
      transferability_status = cs_chr(c$transferability$status),
      granularity_note = NA_character_, references = cs_collapse(unlist(c$refs)), status = "draft",
      stringsAsFactors = FALSE)
    for (m in c$manifestations) {
      man_rows[[length(man_rows) + 1]] <- data.frame(
        capability_id = m$id, level = "manifestation", name = m$name, definition = trimws(cs_chr(m$note)),
        parent_id = c$id, family_id = c$family,
        knowledge_skills = NA_character_, equipment_assets = NA_character_, processes = NA_character_,
        # Optional per-manifestation transferability {status, note}; NA when the entry has none.
        applications = cs_chr(m$technology), transferability_evidence = cs_chr(m$transferability$note),
        transferability_status = cs_chr(m$transferability$status),
        granularity_note = paste0("Technology-specific manifestation (", cs_chr(m$technology), "); ice_ev_relation=", cs_chr(m$ice_ev_relation)),
        references = NA_character_, status = "draft", stringsAsFactors = FALSE)
    }
  }
  do.call(rbind, c(fam_rows, cap_rows, man_rows))
}

cs_compile_relations <- function(capabilities) {
  rows <- list()
  for (c in capabilities$capabilities) {
    for (r in unlist(c$related)) rows[[length(rows) + 1]] <- c(c$id, r, "related")
    for (r in unlist(c$complements)) rows[[length(rows) + 1]] <- c(c$id, r, "complement")
  }
  if (!length(rows)) return(data.frame(capability_id = character(), related_id = character(), relation = character(), note = character()))
  out <- as.data.frame(do.call(rbind, rows), stringsAsFactors = FALSE)
  names(out) <- c("capability_id", "related_id", "relation")
  out$note <- NA_character_
  unique(out)
}

# Curated classification links from the ontology (soc, cpc, naics, knowledge/skill names).
# `onet_elements` (optional data.frame element_id, element_name, domain) resolves O*NET names to ids.
cs_compile_capability_concordances <- function(capabilities, onet_elements = NULL) {
  rows <- list()
  add <- function(id, system, version, codes, method, label = NA_character_) {
    for (code in unlist(codes)) rows[[length(rows) + 1]] <<- data.frame(
      capability_id = id, system = system, version = version, code = as.character(code), code_label = label,
      mapping_quality = "inferred", method = method, score = NA_real_, note = NA_character_, stringsAsFactors = FALSE)
  }
  for (c in capabilities$capabilities) {
    add(c$id, "SOC", "2018", c$soc, "curated_expert")
    add(c$id, "CPC_PATENT", "current", c$cpc, "curated_expert")
    add(c$id, "NAICS", "2017", c$naics, "curated_expert")
    for (nm in c(unlist(c$knowledge), unlist(c$skills))) {
      code <- NA_character_
      if (!is.null(onet_elements)) {
        hit <- onet_elements$element_id[tolower(onet_elements$element_name) == tolower(nm)]
        if (length(hit)) code <- hit[1]
      }
      rows[[length(rows) + 1]] <- data.frame(capability_id = c$id, system = "ONET_ELEMENT", version = "content_model",
        code = ifelse(is.na(code), paste0("name:", nm), code), code_label = nm,
        mapping_quality = ifelse(is.na(code), "ambiguous", "inferred"), method = "curated_expert", score = NA_real_,
        note = ifelse(is.na(code), "O*NET element name not resolved to an id", NA_character_), stringsAsFactors = FALSE)
    }
  }
  out <- do.call(rbind, rows)
  out[!duplicated(out[, c("capability_id", "system", "version", "code")]), ]
}

# Each activity may carry `technology` (set by scripts/66 from its mapping file; default auto) and `segment`.
# Requirement rows give `ice_ev` (auto) and/or `transition` (any technology): transition_relation = transition, else
# ice_ev; ice_ev_relation = ice_ev, else not_vehicle_specific.
cs_compile_activities <- function(pilot) {
  acts <- pilot$activities
  nz <- function(v, d) if (is.null(v) || !length(v)) d else v
  a <- do.call(rbind, lapply(acts, function(x) data.frame(
    activity_id = x$id, name = x$name, description = NA_character_, vehicle_scope = x$scope,
    technology = nz(x$technology, "auto"), segment = nz(x$segment, NA_character_),
    osi_technology = cs_collapse(unlist(x$osi_technology)), aib_nodes = cs_collapse(unlist(x$aib_nodes)),
    naics = cs_collapse(unlist(x$naics)), hs6 = cs_collapse(unlist(x$hs6)), stringsAsFactors = FALSE)))
  m <- do.call(rbind, lapply(acts, function(x) do.call(rbind, lapply(x$requires, function(r) data.frame(
    mapping_id = paste0(x$id, "__", r$cap), capability_id = r$cap, activity_id = x$id, technology = nz(x$technology, "auto"),
    technology_id = cs_collapse(unlist(x$osi_technology)), node_id = cs_collapse(unlist(x$aib_nodes)),
    industrial_process = x$name, requirement_nature = r$nature, essentiality = r$need,
    ice_ev_relation = nz(r$ice_ev, "not_vehicle_specific"), transition_relation = nz(r$transition, nz(r$ice_ev, NA_character_)),
    evidence = r$evidence, evidence_refs = cs_collapse(unlist(r$refs)), basis = r$basis, confidence = r$confidence,
    notes = NA_character_, stringsAsFactors = FALSE)))))
  list(activities = a, applications = m)
}

# Flag mappings whose support is weak: expert judgement with low confidence, or a hypothesis-only basis.
cs_unsupported_assignments <- function(applications) {
  w <- applications$basis == "expert_judgement" & applications$confidence == "low"
  applications[w, c("mapping_id", "basis", "confidence", "evidence")]
}

# Output B matrix: activity x capability with the ice_ev relation and evidence strength.
cs_capability_matrix <- function(applications, capabilities, relation = "ice_ev_relation") {
  m <- applications
  m$evidence_strength <- ifelse(m$basis %in% c("academic_study", "government_report", "official_classification_text") & m$confidence == "high", "strong",
                         ifelse(m$confidence == "low" | m$basis == "expert_judgement", "weak", "moderate"))
  m$capability_name <- capabilities$name[match(m$capability_id, capabilities$capability_id)]
  m$family_id <- capabilities$family_id[match(m$capability_id, capabilities$capability_id)]
  m[, c("activity_id", "industrial_process", "family_id", "capability_id", "capability_name", "essentiality",
        relation, "requirement_nature", "evidence_strength", "basis", "confidence", "evidence")]
}

# Capability-level summary of a technology's transition relation across its activities. spec: a
# config technologies: entry (transition_values new/increasing/declining, class_labels new/declining/mixed/
# increasing/shared). The auto spec reproduces cs_ice_ev_summary exactly.
cs_transition_summary <- function(applications, capabilities, spec, relation = "transition_relation") {
  tv <- spec$transition_values; cl <- spec$class_labels
  base_id <- sub("^(CAP-[A-Z]{3}-[0-9]{3}).*$", "\\1", applications$capability_id)
  s <- split(applications[[relation]], base_id)
  out <- data.frame(capability_id = names(s), stringsAsFactors = FALSE)
  out$n_activities <- vapply(names(s), function(k) length(unique(applications$activity_id[base_id == k])), integer(1))
  out$relations <- vapply(s, function(v) cs_collapse(sort(unique(v))), character(1))
  out$classification <- vapply(s, function(v) {
    v <- unique(v)
    if (all(v %in% tv$new)) cl$new
    else if (all(v %in% tv$declining)) cl$declining
    else if (any(v == tv$declining) && any(v %in% c("shared", tv$increasing, tv$new))) cl$mixed
    else if (any(v %in% c(tv$increasing, tv$new))) cl$increasing
    else cl$shared
  }, character(1))
  out$name <- capabilities$name[match(out$capability_id, capabilities$capability_id)]
  out[order(out$classification, out$capability_id), ]
}

# Capability-level summary of the ICE/EV relation across activities (shared / ev_* / ice_declining).
# Only the auto pilot's activities (ids starting with pilot_prefix) count: the ICE-to-EV relation describes the auto
# pilot, and other technologies (grid equipment, storage, robotics, ...) mark their rows
# not_vehicle_specific, which would otherwise reclassify auto capabilities. NULL uses every activity.
cs_ice_ev_summary <- function(applications, capabilities, pilot_prefix = "ACT-") {
  if (!is.null(pilot_prefix)) applications <- applications[startsWith(applications$activity_id, pilot_prefix), , drop = FALSE]
  base_id <- sub("^(CAP-[A-Z]{3}-[0-9]{3}).*$", "\\1", applications$capability_id)
  s <- split(applications$ice_ev_relation, base_id)
  out <- data.frame(capability_id = names(s), stringsAsFactors = FALSE)
  out$n_activities <- vapply(names(s), function(k) length(unique(applications$activity_id[base_id == k])), integer(1))
  out$relations <- vapply(s, function(v) cs_collapse(sort(unique(v))), character(1))
  out$classification <- vapply(s, function(v) {
    v <- unique(v)
    if (all(v %in% c("ev_new"))) "newly required by EVs"
    else if (all(v %in% "ice_declining")) "potentially declining"
    else if (any(v == "ice_declining") && any(v %in% c("shared", "ev_increasing", "ev_new"))) "mixed: declining in ICE uses, retained elsewhere"
    else if (any(v %in% c("ev_increasing", "ev_new"))) "shared, increasingly important in EVs"
    else "shared between ICE and EV"
  }, character(1))
  out$name <- capabilities$name[match(out$capability_id, capabilities$capability_id)]
  out[order(out$classification, out$capability_id), ]
}
