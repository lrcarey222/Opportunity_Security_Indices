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
ni_check_hashes <- function(recorded, current, what = "changed since the links were built: rerun scripts/neis_integration/01_build_links.R") {
  ids <- names(recorded); now <- unlist(current)[ids]; then <- unlist(recorded)
  bad <- ids[is.na(now) | now != then]
  if (length(bad)) ni_problem("inputs", bad, what) else ni_no_problems()
}

# The legal limits used in the runs and the policy matrix (portfolios.yml) must equal those recorded with their source (instruments.yml).
ni_check_law_limits <- function(law, instruments) {
  pw <- unlist(lapply(instruments$families, function(f) c(f$powers, f$top_up)), recursive = FALSE)
  y <- unique(unlist(lapply(pw, function(p) p$contract_years_max))); s <- unique(unlist(lapply(pw, function(p) if (identical(p$atlas_authority, "osc_10usc149")) p$loan_share_max)))
  open <- vapply(pw, function(p) isTRUE(p$power %in% c("price_contract", "offtake")) && is.null(p$contract_years_max), logical(1))
  ni_bind(if (any(open)) ni_problem("law_limits", vapply(pw[open], function(p) p$name, character(1)), "a purchase power has no contract limit in instruments.yml"),
          if (!identical(as.numeric(y), as.numeric(law$contract_years))) ni_problem("law_limits", "contract_years", paste("portfolios.yml has", law$contract_years, "and instruments.yml has", paste(y, collapse = ", "))),
          if (!identical(as.numeric(s), as.numeric(law$matching_loan_share))) ni_problem("law_limits", "loan_share_max", paste("portfolios.yml has", law$matching_loan_share, "and instruments.yml has", paste(s, collapse = ", "))))
}

# Numbers typed in the integration's settings that another module owns must equal the owner's value now.
#   parameters: parameters.yml; estimates: Evidence Base parameters, by id; learning: PAM's learning block; value_test: portfolios.yml
ni_check_owned_values <- function(parameters, estimates, learning, cutoff_odds, value_test, car_value) {
  out <- ni_no_problems(); bad <- function(id, what, typed, owner) if (!isTRUE(all.equal(ni_num(typed), ni_num(owner)))) out <<- ni_bind(out, ni_problem("owned_values", id, sprintf("%s is typed as %s; the owner has %s", what, ni_or(typed, "blank"), ni_or(owner, "blank"))))
  p <- stats::setNames(parameters$parameters, vapply(parameters$parameters, function(x) x$id, character(1))); e <- estimates[["P-learning_rate"]]
  bad("learning_cells", "the estimate", p$learning_cells$evidence_value, e$central_estimate); bad("learning_cells", "the low end", p$learning_cells$low, e$lower_bound); bad("learning_cells", "the high end", p$learning_cells$high, e$upper_bound)
  for (k in c("learning_cells", "learning_materials")) bad(k, "PAM's rate", p[[k]]$pam_value, learning$b)
  bad("within_plant_learning", "PAM's yearly fall", p$within_plant_learning$pam_value, learning$opex_learning_annual)
  lc <- parameters$learning_cases; bad("model_central", "the cell rate", lc$model_central$cells_b, learning$b); bad("model_central", "the yearly fall", lc$model_central$opex, learning$opex_learning_annual)
  bad("evidence_only", "the cell rate", lc$evidence_only$cells_b, e$central_estimate); bad("value_test", "PAM's cutoff odds", value_test$pam_cutoff_odds, cutoff_odds); bad("value_test", "PAM's car value", value_test$car_value_usd$used, car_value); out
}

# The Explorer's current release and the brief it was read from must be the same release.
ni_check_release <- function(brief, posture_manifest) {
  if (!identical(brief$meta$posture_created, posture_manifest$created)) ni_problem("explorer_release", brief$meta$posture_created, paste("the current posture release is", posture_manifest$created)) else ni_no_problems()
}
