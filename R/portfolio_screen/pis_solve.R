# Input screen: what a given set of purchases covers once more inputs are required, and what is missing (pure; no IO).
# Purchases are held fixed, so these are linear programmes with exact answers; only pis_reach() solves the full plan.

# Hold every choice at a stored portfolio (columns intervention_id, start_year, tranches_used). NULL = no new policy.
pis_pin <- function(model, portfolio = NULL) {
  Z <- model$Z; val <- model$var$lb[Z$var]
  if (!is.null(portfolio) && nrow(portfolio)) for (i in seq_len(nrow(portfolio))) {
    j <- which(Z$id == portfolio$intervention_id[i] & Z$t == portfolio$start_year[i]); j <- j[order(Z$k[j])]
    if (!length(j)) stop("Stored purchase is not in the model: ", portfolio$intervention_id[i])
    left <- portfolio$tranches_used[i]
    for (q in j) { val[q] <- min(left, model$var$ub[Z$var[q]]); left <- left - val[q] }
    if (left > 1e-6) stop("Stored purchase exceeds the model's limit: ", portfolio$intervention_id[i])
  }
  int <- model$var$type[Z$var] == "I"; val[int] <- round(val[int])
  model$var$lb[Z$var] <- val; model$var$ub[Z$var] <- val
  model$var$type <- rep("C", nrow(model$var))
  # rows made only of fixed purchases can miss by rounding; loosen those alone, as pm_flow_max() does
  free <- unique(model$A$i[!model$A$j %in% Z$var])
  tol <- ifelse(seq_len(nrow(model$row)) %in% free, 0, 1e-6 * pmax(1, abs(model$row$rhs)))
  model$row$rhs <- model$row$rhs + ifelse(model$row$dir == "<=", tol, ifelse(model$row$dir == ">=", -tol, 0))
  model
}

# Keep only the stored purchases and committed plants: with purchases fixed the other options are never used, and the model is
# much smaller.
pis_only <- function(data, portfolio = NULL) {
  iv <- data$interventions
  data$interventions <- iv[iv$instruments == "existing_policy" | iv$intervention_id %in% portfolio$intervention_id, , drop = FALSE]
  data
}

pis_fiscal <- function(model) sum(model$metrics$fiscal_pv * model$var$lb[model$Z$var])

pis_cell_expr <- function(model, cid) model$stage_cov[[paste(cid, model$screen$d, model$screen$yr, sep = "|")]]
pis_lp <- function(model, obj, maximize = TRUE) { model$obj <- obj; model$maximize <- maximize; pm_solve_model(model) }
pis_value <- function(e, x) sum(e$expr$coefs * x[e$expr$vars]) + e$expr$const

# Coverage of each cell type with purchases fixed. Trusted inputs are shared out to lift the WORSE-covered cell type as far as it
# goes, then to make as many GWh as possible. nmc_best / lfp_best: that type served first, whatever happens to the other.
pis_coverage <- function(model) {
  cells <- model$screen$cells; ex <- lapply(cells, function(c) pis_cell_expr(model, c)); names(ex) <- cells
  zero <- numeric(nrow(model$var)); w <- function(which) { o <- zero; for (e in ex[which]) o[e$expr$vars] <- o[e$expr$vars] + e$expr$coefs; o }
  o <- zero; o[model$mvar] <- 1; s1 <- pis_lp(model, o)
  if (s1$status != "optimal") stop("coverage problem not solved: ", s1$status)
  m2 <- model; m2$var$lb[model$mvar] <- max(0, s1$x[model$mvar] - 1e-9)
  s2 <- pis_lp(m2, w(cells)); if (s2$status != "optimal") stop("GWh problem not solved: ", s2$status)
  v <- vapply(ex, pis_value, numeric(1), x = s2$x); D <- vapply(ex, function(e) e$demand, numeric(1))
  best <- vapply(cells, function(c) { s <- pis_lp(model, w(c)); pis_value(ex[[c]], s$x) }, numeric(1))
  tot <- pis_lp(model, w(cells))
  data.frame(lowest_coverage = s1$x[model$mvar], nmc_coverage = v[[1]] / D[[1]], lfp_coverage = v[[2]] / D[[2]],
             nmc_gwh = v[[1]], lfp_gwh = v[[2]], total_gwh = sum(v), total_share = sum(v) / sum(D),
             nmc_best = best[[1]] / D[[1]], lfp_best = best[[2]] / D[[2]],
             most_gwh = sum(vapply(ex, pis_value, numeric(1), x = tot$x)))
}

# Rows whose right-hand side is an input's trusted supply. An input made from another input (electrolyte) can only be relieved in
# product already made with trusted salt, so its relief enters its own balance, not its plants' capacity.
pis_supply_row <- function(model, id) {
  d <- model$screen$d; yr <- model$screen$yr
  r <- grep(sprintf("^split_pool\\[%s,", id), model$row$name)
  if (!length(r)) r <- match(sprintf("chain_pool[%s|%s|%d]", id, d, yr), model$row$name)
  r[!is.na(r)]
}

# Add extra trusted supply of `ids` as variables g >= 0 (upper limit `ub`; Inf = as much as wanted).
# For an input made in the US from another screened input, extra supply means extra US mixing capacity, which still needs the salt.
pis_add_relief <- function(model, ids, ub = Inf) {
  for (id in ids) {
    dom <- match(sprintf("chain_dom[%s,%s,%d]", id, model$screen$d, model$screen$yr), model$row$name)
    r <- if (!is.na(dom)) dom else pis_supply_row(model, id)
    if (!length(r)) next                                  # input not used in this case
    model <- pis_add_var(model, sprintf("g[%s]", id), 0, ub)
    model$A$i <- c(model$A$i, r); model$A$j <- c(model$A$j, nrow(model$var)); model$A$v <- c(model$A$v, -1)
  }
  model
}

# Smallest extra trusted supply of the screened inputs that brings both cell types to `floor`, purchases fixed.
# Weighted by each input's own full need, so units do not matter. NULL if no amount is enough.
pis_gap <- function(model, floor, ids = model$screen$inputs) {
  m <- pis_add_relief(model, ids); m$var$lb[m$mvar] <- floor
  D <- stats::setNames(m$data$capabilities$demand_target, m$data$capabilities$capability_id)
  gn <- sprintf("g[%s]", ids); has <- gn %in% m$var$name
  o <- numeric(nrow(m$var)); o[pis_vid(m, gn[has])] <- 1 / pmax(D[ids[has]], 1e-3)
  s <- if (any(has)) pis_lp(m, o, FALSE) else list(status = "optimal", x = m$var$lb)
  if (s$status != "optimal") return(NULL)
  g <- numeric(length(ids)); g[has] <- s$x[pis_vid(m, gn[has])]
  stats::setNames(ifelse(abs(g) < 1e-7, 0, g), ids)
}

# Order of the binding inputs: at each step remove the limit on the one input whose removal helps most, and repeat until the
# floor is back. When no single removal helps, the input that alone gives the lowest coverage goes next.
pis_order <- function(model, ids, floor, alone, tol = 1e-4) {
  build <- function(free) pis_add_relief(model, free)
  free <- character(0); out <- list(); now <- pis_coverage(model); step <- 0
  add <- function(id, cv) out[[length(out) + 1]] <<- cbind(data.frame(step = step, relieved = id), cv)
  add("(none)", now)
  while (now$lowest_coverage < floor - tol && length(setdiff(ids, free))) {
    step <- step + 1; left <- setdiff(ids, free)
    tries <- lapply(left, function(i) pis_coverage(build(c(free, i))))
    gain <- vapply(tries, function(x) x$lowest_coverage, numeric(1)) - now$lowest_coverage
    k <- if (max(gain) > tol) which.max(gain) else which.min(alone[left])
    free <- c(free, left[k]); now <- tries[[k]]; add(left[k], now)
  }
  do.call(rbind, out)
}

# Results that break the one rule every screen must keep: more requirements never raise coverage. `x` has the columns in `by`, plus
# inputs ("(none)", one input, or "ALL"), case and `value`. Returns the offending rows (none = fine).
pis_monotone_problems <- function(x, by, value = "lowest_coverage", tol = 1e-6) {
  g <- interaction(x[by], drop = TRUE); bad <- logical(nrow(x))
  for (k in levels(g)) {
    i <- which(g == k); none <- x[[value]][i][x$inputs[i] == "(none)"]
    if (length(none)) bad[i] <- bad[i] | x[[value]][i] > none[1] + tol
    for (cs in unique(x$case[i])) {
      all9 <- x[[value]][i][x$inputs[i] == "ALL" & x$case[i] == cs]
      if (length(all9)) bad[i] <- bad[i] | (x$case[i] == cs & x[[value]][i] < all9[1] - tol)
    }
  }
  x[bad, , drop = FALSE]
}

# Highest lowest-coverage any mix of the model's own options can reach at the scenario's budget. m is capped at 1. When the time limit
# stops the search, `coverage` is what was found and `bound` what it cannot exceed.
pis_reach <- function(model, time_limit_s = 300) {
  model$var$ub[model$mvar] <- 1
  o <- numeric(nrow(model$var)); o[model$mvar] <- 1; model$obj <- o; model$maximize <- TRUE
  rel <- pm_solve_model(model, types = rep("C", nrow(model$var)))
  s <- pm_solve_model(model, time_limit_s = time_limit_s)
  ok <- s$status == "optimal"; tl <- isTRUE(attr(s$status, "time_limited")) || s$status == "time_limit"
  cv <- if (ok) s$x[model$mvar] else NA_real_
  data.frame(status = as.character(s$status), time_limited = tl, coverage = cv,
             bound = if (tl) min(rel$x[model$mvar], s$raw$info$mip_dual_bound %||% Inf) else cv, lp_bound = rel$x[model$mvar])
}
