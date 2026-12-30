# Portfolio allocation model, goal layer: good portfolios fast, for searches over many tariff packages (pure; no IO).
# The full solver needs minutes per package to get close on some goals, so a search that gives it half a minute compares noise.
# pg_improve() instead (1) solves the problem with plants divisible: a ceiling no portfolio can pass, in seconds; (2) keeps only the
# plants that answer uses, plus those of a starting portfolio, and solves that small problem exactly; (3) frees two or three stages
# at a time with the rest held, and keeps what is better. What it returns is always a real portfolio; it is not proven to be the best.

# One solve of model m between bounds. whole: which yes/no and whole-number variables must be whole. A solve that took far longer than
# its limit was paused (the computer slept) and is run again.
pg_mip <- function(m, lb = m$var$lb, ub = m$var$ub, whole = m$var$type == "I", limit = 10, gap = 1e-3, tries = 3) {
  s <- pm_triplet(m); M <- Matrix::sparseMatrix(i = s$i, j = s$j, x = s$v, dims = c(s$nrow, s$ncol)); d <- m$row$dir; r <- m$row$rhs
  for (k in seq_len(tries)) { t <- Sys.time()
    o <- highs::highs_solve(L = m$obj, lower = lb, upper = ub, A = M, lhs = ifelse(d %in% c(">=", "=="), r, -Inf), rhs = ifelse(d %in% c("<=", "=="), r, Inf), types = ifelse(whole, "I", "C"),
                            maximum = isTRUE(m$maximize), control = highs::highs_control(time_limit = limit, mip_rel_gap = gap, log_to_console = FALSE, output_flag = FALSE))
    late <- grepl("Time limit", o$status_message, ignore.case = TRUE); if (!late || as.numeric(difftime(Sys.time(), t, units = "secs")) < 2 * limit + 30) break }
  pss <- o$info$primal_solution_status; got <- length(o$primal_solution) == length(lb) && !grepl("Infeasible", o$status_message, ignore.case = TRUE) && (identical(pss, "Feasible") || (is.numeric(pss) && isTRUE(pss >= 2)))
  x <- if (got) o$primal_solution else NULL; if (got) x[whole] <- round(x[whole])
  list(x = x, value = if (got) sum(m$obj * x) else NA_real_, bound = o$info$mip_dual_bound, status = if (late) "late" else if (got) "optimal" else if (grepl("Infeasible", o$status_message, ignore.case = TRUE)) "infeasible" else "error")
}

# Stages freed together in turn.
pg_stage_groups <- list(c("US_CELLS_LFP", "US_CAM_LFP", "US_LI_CHEM"), c("US_CELLS_NMC", "US_CAM_NMC", "US_PCAM"), c("US_GRAPHITE", "US_CAM_NMC", "US_PCAM"),
  c("US_CELLS_LFP", "US_CELLS_NMC", "US_LI_CHEM"), c("US_GRAPHITE", "US_CELLS_LFP"), c("US_PCAM", "US_CELLS_NMC"), c("US_GRAPHITE", "US_CAM_LFP", "US_LI_CHEM"))

# The best portfolio found for m's objective. start: a portfolio to begin from, as units by intervention name (pg_units()), which may
# come from another tariff package; x0: a full solution of this very model. cycles: passes over the stage groups, stopping early when
# a pass gains less than `least` (share). starts: several portfolios; the best that this package can use of each is found first, and the
# search goes on from the best of those. need: give up after the first pass when the value is not within `slack` of it.
# Returns x (NULL when no portfolio was found), value, ceiling (from the divisible problem), status.
pg_improve <- function(m, start = NULL, starts = list(), x0 = NULL, cycles = 2, limit = 10, least = 1e-3, need = NULL, slack = 0.03, const = 0) {
  up <- if (isTRUE(m$maximize)) 1 else -1; whole <- m$var$type == "I"; Z <- m$Z; plants <- Z$var[whole[Z$var]]
  lp <- pg_mip(m, whole = rep(FALSE, length(whole)), limit = 60); if (is.null(lp$x)) return(list(x = NULL, value = NA_real_, ceiling = NA_real_, status = if (lp$status == "infeasible") "infeasible" else "time_limit"))
  out <- function(b, st = "optimal") list(x = b$x, value = b$value + const, ceiling = lp$value + const, status = st)
  if (!is.null(need) && up * (lp$value + const - need) < 0) return(list(x = NULL, value = NA_real_, ceiling = lp$value + const, status = "infeasible"))   # cannot reach it at all
  better <- function(a, b) !is.null(a$x) && (is.null(b$x) || up * (a$value - b$value) > 0)
  best <- list(x = x0, value = if (is.null(x0)) NA_real_ else sum(m$obj * x0)); ub <- m$var$ub
  for (u in starts) { u <- u[m$var$name[plants]]; u[is.na(u)] <- 0; ub <- m$var$ub; ub[plants] <- pmin(ub[plants], pmax(m$var$lb[plants], ceiling(u - 1e-6))); a <- pg_mip(m, ub = ub, limit = limit); if (better(a, best)) best <- a }
  if (!is.null(best$x)) x0 <- best$x; ub <- m$var$ub
  use <- lp$x[plants]; if (!is.null(start)) use <- pmax(use, start[m$var$name[plants]], na.rm = TRUE); if (!is.null(x0)) use <- pmax(use, x0[plants])
  ub[plants] <- pmin(ub[plants], ceiling(use - 1e-6)); a <- pg_mip(m, ub = ub, limit = 2 * limit); if (better(a, best)) best <- a
  if (is.null(best$x)) { a <- pg_mip(m, limit = 6 * limit); if (is.null(a$x)) return(list(x = NULL, value = NA_real_, ceiling = lp$value + const, status = if (a$status == "infeasible") "infeasible" else "time_limit")); best <- a }
  cap <- Z$capability_id[whole[Z$var]]
  for (cy in seq_len(cycles)) { was <- best$value
    for (g in pg_stage_groups) { fix <- plants[!cap %in% g]; lb <- m$var$lb; ub <- m$var$ub; lb[fix] <- ub[fix] <- best$x[fix]; a <- pg_mip(m, lb, ub, limit = limit); if (better(a, best)) best <- a }
    if (up * (best$value - was) <= least * max(1, abs(was + const))) break
    if (!is.null(need) && up * (best$value + const - need) < -slack * max(1, abs(need))) break }
  out(best)
}

# Units bought of each plant, by variable name, to start another package from.
pg_units <- function(m, x) stats::setNames(round(x[m$Z$var], 6), m$var$name[m$Z$var])

# pg_solve() for searches. The first question only (quick), or the whole of it: best value, then the cheapest portfolio that delivers it
# (and for balance the most total progress in between). `bound` is the ceiling from the divisible problem.
pg_solve_fast <- function(m, maximize = NULL, targets = list(), balance = NULL, start = NULL, starts = list(), need = NULL, quick = TRUE, limit = 10, cycles = 2, tol = 1e-3) {
  for (n in names(targets)) m <- pg_limit(m, n, targets[[n]])
  if (!is.null(balance)) { balance <- balance[abs(balance$best - balance$start) > 1e-9, ]; m <- pg_balance_model(m, balance); tv <- nrow(m$var); k0 <- 0; m1 <- m; m1$obj[tv] <- 1; m1$maximize <- TRUE } else { m1 <- pg_objective(m, stats::setNames(list(1), maximize), TRUE); k0 <- m$goals[[maximize]]$const %||% 0 }
  s <- pg_improve(m1, start, starts, cycles = cycles, limit = limit, need = need, const = k0)
  r <- list(status = s$status, time_limited = s$status == "time_limit", x = s$x, model = m, bound = s$ceiling, progress = if (is.null(balance)) NULL else s$value, cheapest = FALSE, gap = NA_real_)
  if (is.null(s$x) || quick) return(r)
  if (!is.null(balance)) { terms <- stats::setNames(as.list(1 / (balance$best - balance$start)), balance$goal); m$var$lb[tv] <- s$value - tol; m2 <- pg_objective(m, terms, TRUE); a <- pg_improve(m2, x0 = s$x, cycles = cycles, limit = limit)
    x <- a$x %||% s$x; k <- m2$obj != 0; row <- m$A$nrow + 1; m$A <- list(i = c(m$A$i, rep(row, sum(k))), j = c(m$A$j, which(k)), v = c(m$A$v, m2$obj[k]), nrow = row, ncol = m$A$ncol)
    m$row <- rbind(m$row, data.frame(name = "total_progress", group = "limit", dir = ">=", rhs = sum(m2$obj * x) - 1e-3, requirement = FALSE, scale = 1)) } else { x <- s$x; m <- pg_limit(m, maximize, s$value - tol * max(1, abs(s$value)) * (if (maximize == "states") 0 else 1) - 1e-6) }
  a <- pg_improve(pg_objective(m, list(fiscal_pv = 1), FALSE), x0 = x, cycles = cycles, limit = limit); r$x <- a$x %||% x; r$cheapest <- !is.null(a$x); r
}
