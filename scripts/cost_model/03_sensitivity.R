# Does the test result hang on one uncertain input? Each input with a range is moved to its low and high value, one at a
# time, and the test in config/cost_model.yml is run again. Two more cases come from the config: a nickel cell's cost
# breakdown, and the comparisons that share a source with the inputs set aside. This describes the result. It does not
# replace it.
#
# Inputs: as 02_test_model.R. Output: data/reference/cost_model/sensitivity.csv
# Usage: Rscript scripts/cost_model/03_sensitivity.R   (about half a minute)

suppressMessages(library(yaml))
repo_root <- normalizePath(file.path(dirname(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])), "..", ".."), winslash = "/")
p <- function(...) file.path(repo_root, ...)
source(p("R", "cost_evidence", "cost_evidence.R"))
source(p("R", "cost_model", "cost_model.R"))
source(p("scripts", "cost_model", "read_inputs.R"))

base <- cm_read_inputs(p)
cfg <- base$cfg
all_d <- cm_comparisons(base$evidence, cfg)
tested <- all_d[all_d$product %in% names(cfg$products) & all_d$independent, ]
used <- unique(unlist(cfg$matching$economies[tested$economy]))

run <- function(params, locations, shares = base$shares, d0 = tested) {
  m <- cm_read_inputs(p, params, locations, shares)
  do.call(rbind, lapply(CM_VERSIONS, function(v) {
    d <- d0
    d$estimate <- vapply(seq_len(nrow(d)), function(i) cm_gap(m$shares, cfg$products[[d$product[i]]], unlist(cfg$matching$economies[[d$economy[i]]]), m$ratios_for(v)), numeric(1))
    do.call(rbind, lapply(unique(d$product_group), function(g) {
      r <- cm_test(d[d$product_group == g, ], all_d, cfg$test$marks, base$bands, cfg$test$min_comparisons_per_group)
      data.frame(group = g, version = v, comparisons = r$n, median_abs_error = r$median_abs_error, share_in_band_or_range = r$share_hit, median_signed_error = r$median_signed_error,
                 beats_simple_rule = r$checks$beats_simple_rule, passed = r$passed)
    }))
  }))
}

first <- run(base$params, base$locations)
cases <- list()
add <- function(input, end, params, locations, ..., always = FALSE) {
  r <- run(params, locations, ...)
  if (!always && isTRUE(all.equal(r, first))) return(invisible())   # moves no result
  cases[[length(cases) + 1L]] <<- cbind(input = input, end = end, r)
}
for (i in which(!is.na(base$params$low))) for (end in c("low", "high")) {
  q <- base$params; q$value[i] <- q[[end]][i]
  add(paste(q$parameter[i], q$product[i], q$economy[i]), end, q, base$locations)
}
for (i in which(!is.na(base$locations$low) & base$locations$economy %in% c("CHN", used))) for (end in c("low", "high")) {
  q <- base$locations; x <- q[i, ]
  if (x$economy == "CHN") {   # China's own figure moves for every economy compared with it
    j <- q$variable == x$variable
    q$china_value[j] <- q$china_value[j] * x[[end]] / x$value
  }
  q$value[i] <- x[[end]]
  if (x$economy == "CHN") q$china_value[i] <- x[[end]]
  add(paste(c(x$variable, x$economy, if (x$product != "*") x$product), collapse = " "), end, base$params, q)
}
nickel <- cfg$test$sensitivity$nickel_cell_shares
s <- base$shares; cell <- s$product == "battery-cells"
row <- function(k) cell & s$component %in% k
parts <- cell & !s$component %in% c("labour", "energy", "fixed_opex", "capex")
s$share[parts] <- s$share[parts] / sum(s$share[parts]) * (1 - sum(unlist(nickel)))
plant <- row(c("fixed_opex", "capex"))
s$share[plant] <- s$share[plant] / sum(s$share[plant]) * nickel$plant
s$share[row("labour")] <- nickel$labour; s$share[row("energy")] <- nickel$energy
add("battery cell cost breakdown", "nickel cell", base$params, base$locations, shares = s, always = TRUE)
aside <- unlist(cfg$test$sensitivity$set_aside)
stopifnot(aside %in% tested$row_id)
add("comparisons that share a source", "set aside", base$params, base$locations, d0 = tested[!tested$row_id %in% aside, ], always = TRUE)
out <- do.call(rbind, c(list(cbind(input = "none", end = "as set", first)), cases))
num <- vapply(out, is.double, logical(1)); out[num] <- lapply(out[num], round, 3)
con <- file(p("data", "reference", "cost_model", "sensitivity.csv"), open = "wb"); utils::write.csv(out, con, row.names = FALSE, eol = "\n"); close(con)
moved <- out[out$input != "none", ]
moved$as_set <- out$passed[match(paste(moved$group, moved$version, "none"), paste(out$group, out$version, out$input))]
message(sprintf("%d inputs moved, %d runs", length(unique(moved$input)), nrow(unique(moved[c("input", "end")]))))
for (g in unique(out$group)) for (v in CM_VERSIONS) {
  x <- moved[moved$group == g & moved$version == v, ]
  message(sprintf("  %-10s %-14s median error %.1f to %.1f, lean %+.1f to %+.1f, beats simple rule in %d of %d", g, v, min(x$median_abs_error), max(x$median_abs_error),
                  min(x$median_signed_error), max(x$median_signed_error), sum(x$beats_simple_rule), nrow(x)))
}
flips <- moved[moved$passed != moved$as_set, ]
message(sprintf("Moves that change a verdict: %d", nrow(flips)))
for (i in seq_len(nrow(flips))) message(sprintf("  %s, %s: %s %s %s", flips$input[i], flips$end[i], flips$group[i], flips$version[i], if (flips$passed[i]) "now passes" else "now fails"))
