# Policy-strength slices for the AIB Explorer's Country and Sector policy sections (the "Is policy focused on the right
# places?" section of a Country profile; the Policy activity section of a Sector profile). Pure: takes the policy-module
# bundle (pmod_bundle) and returns small lists, one per country and one per technology; scripts/46 writes them with
# content-hashed names and an index.
#
#   pmod_explorer_cell(c)                  one cell, short field names (the Explorer reads only these)
#   pmod_explorer_country(bundle, iso3, meta)
#   pmod_explorer_sector(bundle, tech, meta)
#   pmod_tech_slug(tech)                   "Electric Grid" -> "electric-grid" (the Sector module's slugs)

pmod_tech_slug <- function(tech) gsub("[^a-z0-9]+", "-", tolower(tech))

pmod_explorer_cell <- function(c) {
  r1 <- function(x) if (is.null(x) || (length(x) == 1 && is.na(x))) NA else round(as.numeric(x), 1)
  roles <- Filter(function(r) !identical(r$role_class, "none"), c$roles %||% list())
  list(tech = c$tech, stage = c$stage, s = r1(c$strength), sl = r1(c$strength_lower), su = r1(c$strength_upper), i = r1(c$intensity),
       pat = c$support_pattern %||% NA, n = as.integer(c$n_records %||% 0L), pos = c$competitive_position %||% NA, verb = c$verb %||% NA,
       need = r1(c$posture_need),
       req = list(choice = r1(c$required$choice), need = r1(c$required$need), competitiveness = r1(c$required$competitiveness),
                  aib_role = r1(c$required$aib_role)),
       roles = I(unique(vapply(roles, function(r) sprintf("%s (%s)", r$role, r$compact), character(1)))),
       top = I(lapply(utils::head(c$top %||% list(), 3), function(t) list(id = t$policy_id, name = t$name %||% t$policy_id,
                                                                            s = r1(t$strength_contribution), i = r1(t$intensity_contribution)))))
}

pmod_explorer_meta <- function(bundle, meta) {
  list(schema = "osi-policy-strength-explorer", schema_version = 1L, methodology_version = meta$methodology_version,
       module_version = bundle$module_version, nipo_extract = meta$nipo_extract, created = meta$created,
       classes = bundle$classes, lenses = lapply(bundle$lenses, function(l) list(id = l$id, label = l$label, question = l$question)))
}

pmod_explorer_country <- function(bundle, iso3, meta) {
  ct <- Filter(function(x) identical(x$iso3, iso3), bundle$countries)[[1]]
  cells <- Filter(function(c) identical(c$iso3, iso3), bundle$cells)
  c(pmod_explorer_meta(bundle, meta),
    list(iso3 = iso3, label = ct$label, set = ct$set, records = ct$records, mean_strength = ct$mean_strength, mean_intensity = ct$mean_intensity,
         cells = I(lapply(cells, pmod_explorer_cell))))
}

pmod_explorer_sector <- function(bundle, tech, meta) {
  label_of <- setNames(vapply(bundle$countries, `[[`, character(1), "label"), vapply(bundle$countries, `[[`, character(1), "iso3"))
  cells <- Filter(function(c) identical(c$tech, tech), bundle$cells)
  c(pmod_explorer_meta(bundle, meta),
    list(tech = tech, slug = pmod_tech_slug(tech), countries = I(unname(lapply(bundle$countries, function(x) list(iso3 = x$iso3, label = x$label, records = x$records)))),
         rows = I(lapply(cells, function(c) c(list(iso3 = c$iso3, label = unname(label_of[c$iso3])), pmod_explorer_cell(c))))))
}
