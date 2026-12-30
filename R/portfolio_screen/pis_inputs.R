# Input screen: add battery inputs the portfolio model leaves out, as requirements with no funding option (pure; no IO).
# Needs R/portfolio loaded. Everything works on a dataset held in memory: no stored dataset or engine file changes.
# Parameters: config/portfolio/pilot_us/input_screen.yml. Method and results: docs/portfolio/INPUT_SCREEN.md.

pis_cases <- c("favourable", "central", "adverse")

# Pick a value by its EFFECT on US cell output, not by its size: more supply helps; more input per unit or a higher Chinese
# share hurts.
pis_pick <- function(p, kind = c("supply", "burden"), case = "central") {
  kind <- match.arg(kind); case <- match.arg(case, pis_cases)
  if (is.numeric(p)) return(as.numeric(p))
  if (case == "central") return(as.numeric(p$central))
  good <- case == "favourable"
  if (!good && isTRUE(p$cap_adverse_at_central)) return(as.numeric(p$central))
  as.numeric(if ((kind == "supply") == good) p$high else p$low)
}

# Problems in the parameter file (character vector, empty = fine).
pis_check_spec <- function(spec) {
  out <- character(0)
  chk <- function(p, where, share = FALSE) {
    v <- c(p$low, p$central, p$high)
    if (length(v) != 3 || is.unsorted(v)) out <<- c(out, paste(where, "low <= central <= high fails"))
    if (any(v < 0) || (share && any(v > 1))) out <<- c(out, paste(where, "out of range"))
    if (is.null(p$tag) || is.null(p$src)) out <<- c(out, paste(where, "has no tag or source"))
  }
  for (id in names(spec$inputs)) {
    s <- spec$inputs[[id]]
    chk(s$trusted_us_2035, paste(id, "US supply")); chk(s$partner_to_us_2035, paste(id, "allied supply"))
    for (l in c(s$links, s$averaged_link)) { chk(l$intensity, paste(id, "intensity")); chk(l$partner_china_share, paste(id, "China share"), TRUE) }
    if (!is.null(s$split)) for (n in c("us_pipeline_intensity", "us_policy_plant_intensity", "partner_intensity", "partner_china_share"))
      chk(s$split[[n]], paste(id, n), grepl("share", n))
    if (is.null(s$links) && is.null(s$split)) out <- c(out, paste(id, "has no use"))
  }
  out
}

# Resolve the chosen inputs to one number per parameter. `case` is one case for all inputs or a named vector by input.
# `change` applies one entry of spec$sensitivities on top.
pis_resolve <- function(spec, ids, case = "central", change = NULL, averaged = FALSE) {
  if (length(case) == 1) case <- stats::setNames(rep(case, length(ids)), ids)
  out <- stats::setNames(lapply(ids, function(id) {
    s <- spec$inputs[[id]]; cs <- case[[id]]
    if (is.null(s)) stop("Unknown input: ", id)
    use <- if (averaged && !is.null(s$averaged_link)) s$averaged_link else s$links
    r <- list(id = id, label = s$label, unit = s$unit, case = cs, via = s$via %||% "",
              us = pis_pick(s$trusted_us_2035, "supply", cs), ally = pis_pick(s$partner_to_us_2035, "supply", cs),
              links = lapply(use, function(l) list(a = pis_pick(l$intensity, "burden", cs), sh = pis_pick(l$partner_china_share, "burden", cs))))
    if (!is.null(s$split)) {
      sp <- s$split
      r$in_model <- sp$in_model
      if (!averaged) r$split <- list(downstream = sp$downstream, pipeline = sp$pipeline_kt,
        a_pipe = pis_pick(sp$us_pipeline_intensity, "burden", cs), a_new = pis_pick(sp$us_policy_plant_intensity, "burden", cs),
        a_ally = pis_pick(sp$partner_intensity, "burden", cs), sh = pis_pick(sp$partner_china_share, "burden", cs))
    }
    if (identical(change$input, id)) {
      if (!is.null(change$trusted_us_2035)) r$us <- change$trusted_us_2035
      if (!is.null(change$partner_to_us_2035)) r$ally <- change$partner_to_us_2035
      for (d in names(change$intensity)) r$links[[d]]$a <- change$intensity[[d]]
      if (!is.null(change$us_policy_plant_share)) { r$split$new_share <- change$us_policy_plant_share; r$split$a_new <- change$intensity_where_used }
    }
    r
  }), ids)
  # products that carry a chosen input to cells but are not themselves chosen (electrolyte for the salt)
  via <- list()
  for (r in out) if (nzchar(r$via) && !r$via %in% ids) via[[r$via]] <- pis_resolve(spec, r$via, r$case)[[1]]
  attr(out, "via") <- via
  out
}

# Share of allied output of `cid` lost for want of Chinese `id`, BEYOND the loss the dataset already takes off that output (its own
# allied survival row for `cid`, against the general delivery rate). Zero when the dataset's loss is as large: a screen adds
# requirements, so it can never give allied output back.
pis_extra_loss <- function(data, d, cid, id, sh) {
  held <- pm_survival(data, d, cid, "partner") / pm_survival(data, d, "", "partner")
  max(0, 1 - (1 - sh * (1 - pm_embedded_survival(data, d, id))) / held)
}

# Trusted supply that arrives in disruption `d`: US output, and allied shipments at the model's delivery rate.
pis_delivered <- function(data, d, id, us, ally) us * pm_survival(data, d, id, "domestic") + ally * pm_survival(data, d, id, "partner")

# Add resolved inputs to a dataset and scenario. Returns list(data, sc, splits). New stages have no interventions.
# Demand (used only to scale numbers, never as a target) is the input needed at the downstream stages' full demand, on the
# same 2030 basis and 2035 multiplier as the scenario's own stages.
pis_add_inputs <- function(data, sc, inputs) {
  splits <- list()
  if (!length(inputs)) return(list(data = data, sc = sc, splits = splits))
  # a salt that reaches cells through another product needs that product as a stage; with ample capacity if it is not screened
  carriers <- attr(inputs, "via")
  for (r in inputs) if (nzchar(r$via) && !r$via %in% names(inputs)) {
    via <- carriers[[r$via]]
    if (is.null(via)) stop(r$id, " reaches cells through ", r$via, ", which is neither screened nor resolved: use pis_resolve()")
    # allied cell makers lose the electrolyte made with Chinese salt, and nothing else
    via$links <- lapply(via$links, function(l) { l$sh <- r$links[[r$via]]$sh; l })
    # US mixing is ample; allied electrolyte ships to the US as it does when electrolyte is screened, so that screening electrolyte
    # as well can only tighten the limit
    via$us <- 1e5
    inputs[[r$via]] <- via
  }
  # carriers first, so that demand of what they use can be worked out
  ids <- names(inputs); ids <- ids[order(ids %in% names(Filter(function(r) nzchar(r$via), inputs)))]
  dm <- sc$economic$demand_mult %||% 1
  mult <- function(cid) if (is.list(dm)) as.numeric(dm[[cid]] %||% dm$default %||% 1) else as.numeric(dm)
  newm <- list(); caps <- data$capabilities; ln <- data$chain_links
  for (id in ids) {
    r <- inputs[[id]]
    lk <- Filter(function(l) l$a > 0, r$links)
    dn <- if (length(lk)) names(lk) else character(0)
    a <- vapply(lk, function(l) l$a, numeric(1))
    if (!is.null(r$split)) { d30 <- r$split$pipeline * max(r$split$a_pipe, 1e-6); d35 <- d30 }
    else {
      base <- caps$demand_target[match(dn, caps$capability_id)]
      ml <- vapply(dn, function(x) newm[[x]] %||% mult(x), numeric(1))
      d30 <- sum(a * base); d35 <- sum(a * base * ml)
    }
    if (d30 <= 0) { d30 <- 1e-6; d35 <- 1e-6 }
    row <- caps[1, ]; row$capability_id <- id; row$label <- r$label; row$unit <- r$unit
    row$stage_id <- "Input"; row$source_ids <- "INPUT-SCREEN-2026-12"; row$param_status <- "estimated"; row$evidence_quality <- "low"
    row$aib_posture <- ""; row$strategic_choice <- ""
    row$demand_target <- d30; row$demand_sensitive <- TRUE; row$baseline_scales_with_demand <- FALSE
    row$baseline_domestic <- r$us; row$baseline_partner <- r$ally; row$baseline_adversary <- max(0, d35 - r$us - r$ally)
    caps <- rbind(caps, row); newm[[id]] <- d35 / d30
    sh <- vapply(dn, function(x) if (identical(x, r$in_model)) pis_extra_loss(data, unlist(sc$security$disruptions)[1], x, id, lk[[x]]$sh) else lk[[x]]$sh, numeric(1))
    if (length(lk)) ln <- rbind(ln, data.frame(link_id = paste0("SCR_", dn, "_", id), downstream = dn, input = id,
      note = "input screen", intensity = unname(a), partner_china_share = unname(sh)))
    if (!is.null(r$split)) splits[[id]] <- c(r$split, list(us = r$us, ally = r$ally))
  }
  rownames(caps) <- NULL; rownames(ln) <- NULL
  data$capabilities <- caps; data$chain_links <- ln
  if (!is.list(dm)) dm <- list(default = dm)
  sc$economic$demand_mult <- c(dm, newm)
  list(data = data, sc = sc, splits = splits)
}

# Append variables and rows to a built model.
pis_add_var <- function(model, name, lb = 0, ub = Inf) {
  model$var <- rbind(model$var, data.frame(name = name, type = "C", lb = lb, ub = ub))
  model$obj <- c(model$obj, 0); model$A$ncol <- nrow(model$var)
  model
}
pis_add_row <- function(model, name, vars, coefs, dir, rhs) {
  k <- nrow(model$row) + 1; keep <- coefs != 0
  model$A$i <- c(model$A$i, rep(k, sum(keep))); model$A$j <- c(model$A$j, vars[keep]); model$A$v <- c(model$A$v, coefs[keep])
  model$A$nrow <- k
  model$row <- rbind(model$row, data.frame(name = name, group = "chain", dir = dir, rhs = rhs, requirement = FALSE, scale = 1))
  model
}
pis_vid <- function(model, name) { v <- match(name, model$var$name); if (anyNA(v)) stop("No model variable ", name[is.na(v)][1]); v }

# An input whose use differs between US pipeline plants, US policy plants and allied makers (iron phosphate). Adds, for each test:
#   p <= pipeline output;  e <= other US capacity + p;  allied output y <= (1 - extra loss) x allied output in the model + b;
#   a_pipe p + a_new (e - p - q) + a_ally b <= trusted supply delivered (relief is added to this row by pis_add_relief).
# q is output of US policy plants that do not use the input: q <= (1 - new_share) x their capacity, and p + q <= e. Without a new_share
# every policy plant uses it at a_new, and q is left out.
# The extra loss is what the screened China share takes beyond the loss already in the dataset (pis_extra_loss); b restores that part only.
pis_add_split_link <- function(model, id, s, d, yr) {
  key <- sprintf("%s,%s,%d", s$downstream, d, yr)
  e <- pis_vid(model, sprintf("e[%s]", key)); y <- pis_vid(model, sprintf("y[%s]", key))
  dom <- match(sprintf("chain_dom[%s]", key), model$row$name); par <- match(sprintf("chain_par[%s]", key), model$row$name)
  model <- pis_add_var(model, sprintf("p[%s,%s]", id, key), 0, s$pipeline); p <- nrow(model$var)
  model <- pis_add_var(model, sprintf("b[%s,%s]", id, key)); b <- nrow(model$var)
  share <- s$new_share %||% 1
  if (share < 1) { model <- pis_add_var(model, sprintf("q[%s,%s]", id, key)); q <- nrow(model$var) }
  at <- function(row, v) { q <- which(model$A$i == row & model$A$j != v); list(v = model$A$j[q], c = model$A$v[q]) }   # -capacity terms
  cd <- at(dom, e); cp <- at(par, y)
  model <- pis_add_row(model, sprintf("split_us[%s,%s]", id, key), c(e, cd$v, p), c(1, cd$c, -1), "<=", model$row$rhs[dom] - s$pipeline)
  if (share < 1) model <- pis_add_row(model, sprintf("split_other[%s,%s]", id, key), c(q, cd$v), c(1, (1 - share) * cd$c), "<=", (1 - share) * (model$row$rhs[dom] - s$pipeline))
  model <- pis_add_row(model, sprintf("split_whole[%s,%s]", id, key), c(p, if (share < 1) q, e), c(1, if (share < 1) 1, -1), "<=", 0)
  sh <- pis_extra_loss(model$data, d, s$downstream, id, s$sh)
  model <- pis_add_row(model, sprintf("split_ally[%s,%s]", id, key), c(y, cp$v, b), c(1, (1 - sh) * cp$c, -1), "<=", (1 - sh) * model$row$rhs[par])
  pis_add_row(model, sprintf("split_pool[%s,%s]", id, key), c(p, e, b, if (share < 1) q), c(s$a_pipe - s$a_new, s$a_new, s$a_ally, if (share < 1) -s$a_new), "<=", pis_delivered(model$data, d, id, s$us, s$ally))
}

# Scenario for the screen: cells only, no floors, one disruption, test year `yr`; budget in $m a year.
pis_scenario <- function(cfg, name, cells, d, yr, budget = 50000) {
  sc <- pm_compose_scenario(cfg, name)
  sc$security$disruptions <- d; sc$security$resilience_years <- yr
  sc$security$floors <- c(list(default = 0), stats::setNames(rep(list(0), length(cells)), cells))
  sc$objective <- list(type = "max_resilience", capabilities = as.list(cells)); sc$fiscal$budget <- budget
  sc
}

# Build the engine's model for a set of inputs.
pis_build <- function(data, sc, inputs = list()) {
  z <- pis_add_inputs(data, sc, inputs)
  p <- pm_validate(z$data); if (nrow(p)) stop("screened dataset fails validation: ", paste(p$id, p$problem, collapse = "; "))
  m <- pm_build_model(z$data, z$sc)
  d <- unlist(z$sc$security$disruptions)[1]; yr <- unlist(z$sc$security$resilience_years)[1]
  for (id in names(z$splits)) m <- pis_add_split_link(m, id, z$splits[[id]], d, yr)
  m$screen <- list(inputs = names(inputs), splits = names(z$splits), d = d, yr = yr, cells = unlist(z$sc$objective$capabilities))
  m
}
