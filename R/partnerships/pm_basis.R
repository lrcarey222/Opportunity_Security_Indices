# The posture basis of a memo (QC reconciliation 2026-12-10, issue 1): every partnership, compact and group memo
# records the posture bundle it agrees with, and is built only when the strategic-position table it reads
# (scripts/26, --processed-dir) gives the same choice in every cell as the shipped posture bundle (scripts/91).
# Pure: the caller reads the table and the bundle's core document.

# tbl: strategic_position_tbl (iso3, tech, supply_chain, strategic_posture, compete_mode, deploy_mode).
# core: the posture core document read with jsonlite::fromJSON(simplifyVector = TRUE) (countries, meta$techs,
# meta$stages, cells$c/t/s/p/m/dm). Returns the number of bundle cells, those the table lacks, those whose
# posture, compete mode or deploy mode differ, and up to `n_examples` of them ("ISO|tech|stage").
pm_posture_basis <- function(tbl, core, n_examples = 5L) {
  code <- c(secure = "S", compete = "C", deploy = "D", not_assessed = "N")
  iso <- if (is.list(core$countries) && !is.null(core$countries$iso3)) core$countries$iso3 else unlist(core$countries)
  ce <- core$cells
  key_b <- paste(iso[ce$c + 1L], unlist(core$meta$techs)[ce$t + 1L], unlist(core$meta$stages)[ce$s + 1L], sep = "|")
  x <- tbl[!is.na(tbl$strategic_posture), , drop = FALSE]
  i <- match(key_b, paste(x$iso3, x$tech, x$supply_chain, sep = "|"))
  same <- function(a, b) { a <- as.character(a); b <- as.character(b); (is.na(a) & is.na(b)) | (!is.na(a) & !is.na(b) & a == b) }
  ok <- !is.na(i) &
    same(unname(code[as.character(x$strategic_posture[i])]), ce$p) &
    same(x$compete_mode[i], ce$m) &
    same(x$deploy_mode[i], ce$dm)
  list(n_cells = length(key_b), n_missing = sum(is.na(i)), n_mismatch = sum(!ok),
       examples = utils::head(key_b[!ok], n_examples))
}

# The AIB basis: the compact roles the memo reads (aib_compact_country_roles.csv in --aib-dir; allied rows) against
# the shipped AIB bundle's strategic.compactRoles (data.frame with compact, iso3, role). Returns the number of
# bundle roles, those the table lacks or gives another role, the table's allied roles the bundle lacks, and up to
# `n_examples` of them ("compact|ISO").
pm_aib_basis <- function(roles, bundle_roles, n_examples = 5L) {
  allied <- toupper(as.character(roles$allied)) %in% "TRUE"
  r <- roles[allied, , drop = FALSE]
  key_t <- paste(r$strategic_compact_id, r$iso3, sep = "|")
  key_b <- paste(bundle_roles$compact, bundle_roles$iso3, sep = "|")
  i <- match(key_b, key_t)
  bad_b <- is.na(i) | as.character(r$compact_role[i]) != as.character(bundle_roles$role)
  bad_b[is.na(bad_b)] <- TRUE
  extra <- setdiff(key_t, key_b)
  list(n_roles = length(key_b), n_mismatch = sum(bad_b), n_extra = length(extra),
       examples = utils::head(c(key_b[bad_b], extra), n_examples))
}
