# What the test page shows of the cost model: what goes into the cost in China, and how the model did on each run of its
# test. No modelled cost is written (config/cost_model.yml, test: shows_estimates and second_run_rule). Pure functions (no IO).
# Needs cost_model.R. Caller: scripts/cost_model/04_export_cost_model.R.

CM_MAKEUP <- list(materials = "materials", energy = "energy", labour = "labour", plant = c("fixed_opex", "capex"), other = "other")

#' China's cost of a product by input, in percent. A chain counts every upstream step's inputs; a step counts its own only,
#' without the part made in the step before.
#' @param product list from config/cost_model.yml: shares and chain
#' @return named numeric over CM_MAKEUP, summing to 100
cm_makeup <- function(shares, product) {
  walk <- function(name, chain) {
    s <- shares[shares$product == name, , drop = FALSE]
    up <- grepl("^upstream:", s$component)
    out <- setNames(numeric(length(CM_INPUTS)), CM_INPUTS)
    out[s$component[!up]] <- s$share[!up]
    if (!chain) return(out / sum(out))
    for (i in which(up)) out <- out + s$share[i] * walk(sub("^upstream:", "", s$component[i]), TRUE)
    out / sum(out)
  }
  x <- walk(product$shares, isTRUE(product$chain))
  vapply(CM_MAKEUP, function(k) 100 * sum(x[k]), numeric(1))
}

#' The page's bundle, ready for jsonlite::toJSON(auto_unbox = TRUE).
#' @param results one list(summary, comparisons) for each run in config/cost_model.yml (test: runs), in the same order
cm_bundle <- function(shares, results, cfg) {
  if (!isFALSE(cfg$test$shows_estimates)) stop("this bundle carries no estimates: add them here before turning shows_estimates on")
  r1 <- function(x) round(x, 1)
  makeup <- lapply(names(cfg$products), function(id) {
    pr <- cfg$products[[id]]
    src <- unique(shares$source[shares$product == pr$shares])
    out <- c(list(id = id, label = pr$label, group = pr$group), as.list(r1(cm_makeup(shares, pr))), list(sources = I(src)))
    out$note <- pr$makeup_note
    out
  })
  of_run <- function(summary, comparisons) lapply(unique(summary$group), function(g) {
    d <- comparisons[comparisons$product_group == g & comparisons$independent & comparisons$version == comparisons$version[1], ]
    list(id = g, label = cfg$groups[[g]], from_one_study = max(table(d$publisher)), versions = I(lapply(which(summary$group == g), function(i) {
      s <- summary[i, ]
      list(id = s$version, comparisons = s$comparisons, passed = s$passed, checks = I(list(
        list(id = "as_close_as_publishers", result = r1(s$median_abs_error), mark = r1(s$publisher_disagreement), passed = s$as_close_as_publishers),
        list(id = "band_or_range", result = r1(100 * s$share_in_band_or_range), mark = r1(100 * cfg$test$marks$min_share_in_band_or_range), passed = s$band_or_range),
        list(id = "no_lean", result = r1(s$median_signed_error), mark = cfg$test$marks$max_abs_median_signed_error, passed = s$no_lean),
        list(id = "beats_simple_rule", result = r1(s$model_error_where_simple), mark = r1(s$simple_rule_error), passed = s$beats_simple_rule))))
    })))
  })
  runs <- Map(function(run, r) list(id = run$run, label = run$label, groups = I(of_run(r$summary, r$comparisons))), cfg$test$runs, results)
  used <- unique(unlist(lapply(makeup, `[[`, "sources")))
  list(schema = "osi-cost-model", version = 1L, as_of = cfg$as_of, groups = lapply(names(cfg$groups), function(g) list(id = g, label = cfg$groups[[g]])),
       makeup = I(makeup), runs = I(unname(runs)),
       sources = I(lapply(used, function(id) { x <- cfg$sources[[id]]; list(id = id, label = x$label, citation = x$citation, url = x$url, licence = x$licence, reuse = x$reuse) })))
}
