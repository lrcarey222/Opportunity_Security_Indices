# Cost model: production cost in an economy relative to China, from cost shares and local conditions.
# Pure functions (no IO). Data: data/reference/cost_model/; settings and the test: config/cost_model.yml;
# callers: scripts/cost_model/. Nothing here feeds a score or a published choice.
#
# cost(economy) / cost(China) = [ sum over inputs of share_in_china x (price or quantity there / in China) ] / relative yield
#
# Labour is not divided by yield: staff per unit of good output is held the same everywhere (config/cost_model.yml).
#
# The shares are China's, so every share vector sums to 1 and the ratio for China is 1 by construction. The gap is the
# ratio less one. No parameter is fitted to a published gap.

# other: what a company's accounts leave over (freight, consumables, repairs). It costs the same everywhere, because the
# filings do not say how much of it is upkeep.
CM_INPUTS <- c("materials", "energy", "labour", "fixed_opex", "capex", "other")
CM_VERSIONS <- c("location_only", "full")
CM_LOCATION <- c("labour_usd_hour", "electricity_usd_mwh", "heat_usd_mwh", "wacc")
CM_PARAMETERS <- c("plant_cost", "materials", "yield", "staffing", "utilisation", "life", "heat_share")

#' Yearly payment per dollar of plant: the capital recovery factor.
cm_crf <- function(rate, years) {
  ifelse(rate == 0, 1 / years, rate * (1 + rate)^years / ((1 + rate)^years - 1))
}

#' Problems in the model's input tables, as a character vector (empty when they are sound).
#' @param shares product, component (an input, or upstream:<product>), share
#' @param locations economy, product ("*" for any), variable, value, china_value (China's figure on the same basis)
#' @param params product, economy, parameter, value (see cm_param for how a row is chosen)
#' @param sources ids of the sources in config/cost_model.yml
#' @param known list(locations, params, economies): the product names each table's lookups use, and the economies. A row
#'   under any other name would be passed over in silence.
cm_problems <- function(shares, locations, params = NULL, sources = NULL, known = NULL) {
  out <- character()
  say <- function(bad, text) if (length(bad)) out <<- c(out, paste0(text, ": ", paste(bad, collapse = ", ")))
  sums <- tapply(shares$share, shares$product, sum)
  say(names(sums)[abs(sums - 1) > 0.005], "shares do not sum to 1")
  if (any(is.na(shares$share) | shares$share < 0)) out <- c(out, "a share is missing or negative")
  say(setdiff(sub("^upstream:", "", grep("^upstream:", shares$component, value = TRUE)), shares$product), "upstream product has no shares")
  say(setdiff(grep("^upstream:", shares$component, value = TRUE, invert = TRUE), CM_INPUTS), "unknown component")
  if (anyDuplicated(shares[c("product", "component")])) out <- c(out, "a share is given twice")
  if (anyDuplicated(locations[c("economy", "product", "variable")])) out <- c(out, "a location value is given twice")
  any_product <- locations[locations$product == "*", ]
  say(setdiff(outer(unique(locations$economy), CM_LOCATION, paste), paste(any_product$economy, any_product$variable)), "missing location values")
  if (any(is.na(locations$value) | locations$value <= 0 | is.na(locations$china_value) | locations$china_value <= 0)) out <- c(out, "a location value is missing or not positive")
  china <- locations[locations$economy == "CHN", ]
  if (!nrow(china)) out <- c(out, "no row for China")
  if (any(china$value != china$china_value)) out <- c(out, "China's own value differs from the figure it is compared with")
  if (!is.null(params)) {
    if (anyDuplicated(params[c("product", "economy", "parameter")])) out <- c(out, "a parameter is given twice")
    say(setdiff(params$parameter, CM_PARAMETERS), "unknown parameter")
    if (any(is.na(params$value))) out <- c(out, "a parameter has no value")
  }
  if (!is.null(known)) {
    say(c(setdiff(params$product, c(known$params, "*")), setdiff(locations$product, c(known$locations, "*"))), "unknown product")
    say(setdiff(c(params$economy, locations$economy), c(known$economies, "*")), "unknown economy")
  }
  if (!is.null(sources)) say(setdiff(c(shares$source, locations$source, params$source), sources), "source not described in config/cost_model.yml")
  out
}

#' One location value: the product's own row where there is one, otherwise the row for any product.
cm_loc <- function(locations, economy, variable, column = "value", product = "*") {
  hit <- function(w) locations[[column]][locations$economy == economy & locations$variable == variable & locations$product == w]
  v <- hit(product)
  if (!length(v)) v <- hit("*")
  if (length(v) != 1L) stop("location value not found once: ", economy, " ", variable)
  v
}

#' One parameter for a product in an economy: the most specific row. The product is tried before its group, then any
#' product; within each, the economy, then the economy it is read as, then its class (advanced or emerging), then any.
#' @param groups named character: product -> group ("solar", "batteries")
#' @param economies named list from config/cost_model.yml: class, and optionally like
cm_param <- function(params, product, economy, parameter, groups, economies) {
  e <- economies[[economy]]
  who <- c(economy, e$like, e$class, "*")
  what <- c(product, if (product %in% names(groups)) groups[[product]], "*")
  x <- params[params$parameter == parameter, , drop = FALSE]
  for (w in what) for (k in who) {
    i <- which(x$product == w & x$economy == k)
    if (length(i)) return(x$value[i[1]])
  }
  stop("no value for ", parameter, ": ", product, " in ", economy)
}

#' Price or quantity of each input in one economy relative to China, for one product.
#' @param par function(parameter) returning this product's value in this economy
#' @param version location_only: labour, energy and financing prices. full: also plant cost, use of capacity, staffing,
#'   yield and material prices.
#' @return list(ratios = named numeric over CM_INPUTS, yield = relative yield)
cm_ratios <- function(locations, economy, par, version = "full", product = "*") {
  stopifnot(version %in% CM_VERSIONS)
  if (economy == "CHN") return(list(ratios = setNames(rep(1, length(CM_INPUTS)), CM_INPUTS), yield = 1))
  at <- function(variable, column = "value") cm_loc(locations, economy, variable, column, product)
  r <- function(variable) at(variable) / at(variable, "china_value")
  heat <- par("heat_share")
  energy <- (1 - heat) * r("electricity_usd_mwh") + heat * r("heat_usd_mwh")
  finance <- cm_crf(at("wacc"), par("life")) / cm_crf(at("wacc", "china_value"), par("life"))
  if (version == "location_only") {
    return(list(ratios = c(materials = 1, energy = energy, labour = r("labour_usd_hour"), fixed_opex = 1, capex = finance, other = 1), yield = 1))
  }
  plant <- par("plant_cost") / par("utilisation")   # upkeep and overhead follow the plant's cost, as in the IEA's shares
  list(ratios = c(materials = par("materials"), energy = energy, labour = r("labour_usd_hour") * par("staffing"),
                  fixed_opex = plant, capex = plant * finance, other = 1), yield = par("yield"))
}

#' One product in one economy: cost relative to China and the gap by cause, in points of China's cost.
#' @param ratios_for function(product, economy) returning what cm_ratios returns
#' @param chain TRUE: each upstream step is made in the same economy. FALSE: the step alone, upstream left out.
#' @return list(ratio, parts) where parts is named over CM_INPUTS plus yield and upstream and sums to 100 x (ratio - 1)
cm_cost <- function(shares, product, economy, ratios_for, chain = FALSE) {
  s <- shares[shares$product == product, , drop = FALSE]
  if (!nrow(s)) stop("no shares for ", product)
  is_up <- grepl("^upstream:", s$component)
  own <- setNames(s$share[!is_up], s$component[!is_up])
  up <- setNames(s$share[is_up], sub("^upstream:", "", s$component[is_up]))
  if (!chain) { own <- own / sum(own); up <- up[0] }   # the step alone is a cost of its own
  x <- ratios_for(product, economy)
  parts <- setNames(numeric(length(CM_INPUTS)), CM_INPUTS)
  parts[names(own)] <- 100 * own * (x$ratios[names(own)] - 1)
  upstream <- if (length(up)) sum(vapply(names(up), function(u) 100 * up[[u]] * (cm_cost(shares, u, economy, ratios_for, TRUE)$ratio - 1), numeric(1))) else 0
  before <- 1 + (sum(parts) + upstream) / 100
  labour <- if ("labour" %in% names(own)) own[["labour"]] * x$ratios[["labour"]] else 0
  lost <- (before - labour) * (1 / x$yield - 1)   # everything but labour is spent on cells that fail too
  list(ratio = before + lost, parts = c(parts, yield = 100 * lost, upstream = upstream))
}

#' The gap by cause with every upstream step's causes added in, in points of the product's cost in China. Yield is what
#' the product's own losses add; it includes the losses on the upstream material they waste.
#' @return named numeric over CM_INPUTS and yield, summing to the gap
cm_causes <- function(shares, product, economy, ratios_for) {
  walk <- function(name, chain) {
    parts <- cm_cost(shares, name, economy, ratios_for, chain)$parts
    out <- parts[c(CM_INPUTS, "yield")]
    if (!chain) return(out)
    s <- shares[shares$product == name & grepl("^upstream:", shares$component), , drop = FALSE]
    for (i in seq_len(nrow(s))) out <- out + s$share[i] * walk(sub("^upstream:", "", s$component[i]), TRUE)
    out
  }
  walk(product$shares, isTRUE(product$chain))
}

#' The gap to China in percent for one product and one or more economies (a region is the mean of its economies).
#' @param product list from config/cost_model.yml: shares (whose cost shares to use) and chain
cm_gap <- function(shares, product, economies, ratios_for) {
  mean(vapply(economies, function(e) 100 * (cm_cost(shares, product$shares, e, ratios_for, isTRUE(product$chain))$ratio - 1), numeric(1)))
}

#' The same gap when only this step moves and every upstream part keeps its price in China. For published figures that move
#' one plant and count the bought-in parts in its cost.
cm_gap_parts_at_china_price <- function(shares, product, economies, ratios_for) {
  only_this <- function(p, e) ratios_for(p, if (p == product$shares) e else "CHN")
  cm_gap(shares, list(shares = product$shares, chain = TRUE), economies, only_this)
}

#' Cost shares with the return on and of the plant (capex) taken out of every step, so that each product's shares sum to 1
#' again and an upstream step weighs what it costs without its own plant. Upkeep and overhead stay.
cm_without_plant <- function(shares) {
  is_up <- grepl("^upstream:", shares$component)
  kept <- function(product) {   # what is left of one unit of cost
    s <- shares$product == product
    u <- which(s & is_up)
    sum(shares$share[s & !is_up & shares$component != "capex"]) +
      sum(vapply(u, function(i) shares$share[i] * kept(sub("^upstream:", "", shares$component[i])), numeric(1)))
  }
  left <- vapply(unique(shares$product), kept, numeric(1))
  shares$share[is_up] <- shares$share[is_up] * left[sub("^upstream:", "", shares$component[is_up])]
  shares$share <- shares$share / left[shares$product]
  shares[shares$component != "capex", , drop = FALSE]
}

#' The model's gap for each published comparison, on the publisher's scope (matching: without_plant_cost).
#' @param d rows of cm_comparisons whose product the model has
cm_estimates <- function(d, shares, cfg, ratios_for) {
  no_plant <- cm_without_plant(shares)
  vapply(seq_len(nrow(d)), function(i) {
    s <- if (d$row_id[i] %in% unlist(cfg$matching$without_plant_cost)) no_plant else shares
    cm_gap(s, cfg$products[[d$product[i]]], unlist(cfg$matching$economies[[d$economy[i]]]), ratios_for)
  }, numeric(1))
}

#' The model's figure for each check that does not count towards the test (secondary_checks.csv): a gap, a gap with
#' bought-in parts at their price in China, or the points one or more causes add. Several economies give their mean.
#' @param sec rows with kind, product, economies (space between), version and cause (+ between)
#' @param ratios_for function(version) returning what cm_gap takes as ratios_for
cm_side_checks <- function(sec, shares, cfg, ratios_for) {
  vapply(seq_len(nrow(sec)), function(i) {
    ratios <- ratios_for(sec$version[i]); product <- cfg$products[[sec$product[i]]]; economies <- strsplit(sec$economies[i], " ")[[1]]
    if (sec$kind[i] == "gap") return(cm_gap(shares, product, economies, ratios))
    if (sec$kind[i] == "gap_parts_at_china_price") return(cm_gap_parts_at_china_price(shares, product, economies, ratios))
    causes <- strsplit(sec$cause[i], "+", fixed = TRUE)[[1]]
    mean(vapply(economies, function(e) sum(cm_causes(shares, product, e, ratios)[causes]), numeric(1)))
  }, numeric(1))
}

#' The published gap a model estimate is compared with: tariffs inside the figure taken out first.
cm_published_gap <- function(value, china, tariff = 0) 100 * ((value - tariff) / china - 1)

#' Every published gap the evidence table counts, matched to a product and economies of the model. Gaps that leave plant
#' cost out are not counted there but are used here, against the model without plant cost (matching: without_plant_cost). A figure that holds more
#' than the model's step is restated first (matching: restated). Products the test does not use are dropped (matching:
#' not_in_test).
#' @param rows cost_evidence.csv; @param cfg config/cost_model.yml
#' @return data.frame: row_id, product, product_group, group, economy, publisher, published, independent
cm_comparisons <- function(rows, cfg) {
  unused <- unlist(cfg$matching$not_in_test)
  no_plant <- unlist(cfg$matching$without_plant_cost)
  full_scope <- rows$row_id[rows$role %in% c("estimate", "context") & rows$case == "baseline" & rows$compare_basis == "cost_vs_cost"]
  if (length(bad <- setdiff(no_plant, full_scope))) stop("without_plant_cost must name rows that compare cost with cost: ", paste(bad, collapse = ", "))
  d <- rows[(rows$role == "estimate" | rows$row_id %in% no_plant) & !rows$product %in% unused, , drop = FALSE]
  tariff <- unlist(cfg$matching$tariffs_inside)
  china <- rows$value[match(d$compare_to, rows$row_id)]
  inside <- ifelse(d$row_id %in% names(tariff), tariff[d$row_id], 0)
  restated <- unlist(cfg$matching$restated)
  unknown <- setdiff(c(names(tariff), names(restated), no_plant), d$row_id)
  if (length(unknown)) stop("matching names a row that is not in the test: ", paste(unknown, collapse = ", "))
  value <- ifelse(d$row_id %in% names(restated), restated[d$row_id], d$value)
  data.frame(row_id = d$row_id, product = d$product,
             product_group = vapply(d$product, function(k) cfg$products[[k]]$group %||% NA_character_, character(1), USE.NAMES = FALSE),
             group = d$group, economy = d$economy, publisher = d$source,
             published = ifelse(is.na(d$gap_stated), cm_published_gap(value, china, inside), d$gap_stated),
             independent = !d$source %in% names(cfg$matching$not_independent), stringsAsFactors = FALSE)
}

`%||%` <- function(a, b) if (is.null(a)) b else a

cm_same_band <- function(estimate, published, bands) ce_band(estimate, bands) == ce_band(published, bands)

#' The simple rule the model has to beat: for each comparison, the economy group's average published gap on the other
#' products. NA when the group has no other product.
cm_simple_rule <- function(d) {
  vapply(seq_len(nrow(d)), function(i) {
    o <- d$group == d$group[i] & d$product != d$product[i]
    if (any(o)) mean(d$published[o]) else NA_real_
  }, numeric(1))
}

#' How far apart two publishers are on the same product and economy group: the median absolute difference over all pairs.
cm_publisher_disagreement <- function(d) {
  key <- paste(d$product, d$group)
  diffs <- unlist(lapply(split(seq_len(nrow(d)), key), function(i) {
    if (length(i) < 2L) return(NULL)
    p <- utils::combn(i, 2)
    abs(d$published[p[1, ]] - d$published[p[2, ]])[d$publisher[p[1, ]] != d$publisher[p[2, ]]]
  }))
  if (length(diffs)) stats::median(diffs) else NA_real_
}

#' The test set in config/cost_model.yml, on the independent comparisons of one product group.
#' @param d data.frame: row_id, product, product_group, group, publisher, published, estimate, independent
#' @param all_d the same table for every published gap used in the test, from which the simple rule and the published ranges come
#' @return list of the four results, each with its mark, and `passed`
cm_test <- function(d, all_d, marks, bands, min_n) {
  d$simple <- cm_simple_rule(all_d)[match(d$row_id, all_d$row_id)]
  d <- d[d$independent, , drop = FALSE]
  n <- nrow(d)
  if (n < min_n) return(list(n = n, passed = FALSE, reason = "too few independent comparisons"))
  err <- d$estimate - d$published
  # inside the range of every publisher used in the test on this product and group, or in the same band as the published figure
  rng <- t(vapply(seq_len(n), function(i) range(all_d$published[all_d$product == d$product[i] & all_d$group == d$group[i]]), numeric(2)))
  hit <- cm_same_band(d$estimate, d$published, bands) | (d$estimate >= rng[, 1] & d$estimate <= rng[, 2])
  # publishers are compared with each other on this group's products only
  disagreement <- cm_publisher_disagreement(all_d[all_d$product_group %in% d$product_group, , drop = FALSE])
  has_simple <- !is.na(d$simple)
  res <- list(
    n = n,
    median_abs_error = stats::median(abs(err)), publisher_disagreement = disagreement,
    share_hit = mean(hit), median_signed_error = stats::median(err),
    model_abs_error_where_simple = stats::median(abs(err[has_simple])), simple_abs_error = stats::median(abs(d$simple - d$published)[has_simple]),
    error_80 = unname(stats::quantile(abs(err), 0.8)))
  res$checks <- list(
    as_close_as_publishers = isTRUE(res$median_abs_error <= disagreement),
    band_or_range = res$share_hit >= marks$min_share_in_band_or_range,
    no_lean = abs(res$median_signed_error) <= marks$max_abs_median_signed_error,
    beats_simple_rule = isTRUE(res$model_abs_error_where_simple < res$simple_abs_error))
  res$passed <- all(unlist(res$checks))
  res
}
