# NEIS integration: the contract between modules (pure; no IO). Checks that every variable has one owner, that information
# only flows forward, that shared identifiers resolve, and that recorded inputs have not changed since the links were built.

ni_or <- function(a, b) if (is.null(a) || length(a) == 0 || (length(a) == 1 && is.na(a))) b else a
ni_chr <- function(x) if (is.null(x) || !length(x)) NA_character_ else paste(unlist(x), collapse = ";")
ni_num <- function(x) if (is.null(x) || !length(x)) NA_real_ else suppressWarnings(as.numeric(x[[1]]))
ni_split <- function(x) { x <- trimws(unlist(strsplit(as.character(x), ";", fixed = TRUE))); x[!is.na(x) & nzchar(x)] }
ni_problem <- function(what, id, problem) data.frame(check = what, id = as.character(id), problem = problem, stringsAsFactors = FALSE)
ni_no_problems <- function() ni_problem(character(0), character(0), character(0))
ni_bind <- function(...) { x <- Filter(function(d) !is.null(d) && nrow(d) > 0, list(...)); if (length(x)) do.call(rbind, x) else ni_no_problems() }

# Information flows forward only: every edge must go to a later step, and no step may feed an earlier one through others.
ni_check_edges <- function(module) {
  s <- unlist(module$steps); out <- ni_no_problems()
  for (e in module$edges) {
    a <- match(e$from, s); b <- match(e$to, s)
    if (is.na(a) || is.na(b)) out <- ni_bind(out, ni_problem("edges", paste(e$from, "->", e$to), "unknown step"))
    else if (b <= a) out <- ni_bind(out, ni_problem("edges", paste(e$from, "->", e$to), "goes backwards"))
  }
  out
}

# One owner per variable; every owner's source is declared.
ni_check_sources <- function(auth, module) {
  known <- c(names(module$sources), "instruments", "pam_runs")
  dup <- auth$variable[duplicated(tolower(trimws(auth$variable)))]
  bad <- auth$source_id[!auth$source_id %in% known]
  ni_bind(if (length(dup)) ni_problem("authoritative_sources", dup, "more than one owner"),
          if (length(bad)) ni_problem("authoritative_sources", bad, "source not declared in module.yml"),
          if (any(!nzchar(auth$owner) | is.na(auth$owner))) ni_problem("authoritative_sources", auth$variable[!nzchar(auth$owner) | is.na(auth$owner)], "no owner"))
}

# Shared identifiers resolve in the modules that own them.
ni_check_chain <- function(chain, pam_capabilities, brief, activities, aib_node_ids, plant_ids) {
  out <- ni_no_problems(); cp <- chain$capabilities
  miss <- setdiff(pam_capabilities, names(cp)); extra <- setdiff(names(cp), pam_capabilities)
  if (length(miss)) out <- ni_bind(out, ni_problem("chain", miss, "PAM capability with no shared identifier"))
  if (length(extra)) out <- ni_bind(out, ni_problem("chain", extra, "not a PAM capability"))
  for (id in names(cp)) {
    x <- cp[[id]]; cell <- brief$cells[[x$aib_cell]]
    if (is.null(cell)) { out <- ni_bind(out, ni_problem("chain", id, paste("unknown Explorer cell", x$aib_cell))); next }
    if (is.null(cell$layers[[x$aib_layer]])) out <- ni_bind(out, ni_problem("chain", id, paste("unknown Explorer layer", x$aib_layer)))
    a <- setdiff(unlist(x$activities), activities); if (length(a)) out <- ni_bind(out, ni_problem("chain", id, paste("unknown activity", paste(a, collapse = ", "))))
    n <- setdiff(unlist(x$aib_nodes), aib_node_ids); if (length(n)) out <- ni_bind(out, ni_problem("chain", id, paste("unknown AIB node", paste(n, collapse = ", "))))
    p <- setdiff(unlist(x$plants), plant_ids); if (length(p)) out <- ni_bind(out, ni_problem("chain", id, paste("unknown PAM plant", paste(p, collapse = ", "))))
    for (b in c("aib_basis", "capability_basis", "atlas_basis")) if (!ni_or(x[[b]], "") %in% c("exact", "broader", "partial")) out <- ni_bind(out, ni_problem("chain", id, paste("bad", b)))
  }
  out
}

# Drift: recorded input hashes against the hashes of the files now.
ni_check_hashes <- function(recorded, current) {
  ids <- names(recorded); now <- unlist(current)[ids]; then <- unlist(recorded)
  bad <- ids[is.na(now) | now != then]
  if (length(bad)) ni_problem("inputs", bad, "changed since the links were built: rerun scripts/neis_integration/01_build_links.R") else ni_no_problems()
}

# The Explorer's current release and the brief it was read from must be the same release.
ni_check_release <- function(brief, posture_manifest) {
  if (!identical(brief$meta$posture_created, posture_manifest$created)) ni_problem("explorer_release", brief$meta$posture_created, paste("the current posture release is", posture_manifest$created)) else ni_no_problems()
}
