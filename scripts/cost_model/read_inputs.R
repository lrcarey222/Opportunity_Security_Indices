# Reads the cost model's inputs for the scripts in this folder (the functions in R/cost_model/ do no IO).

cm_read_table <- function(path) utils::read.csv(path, stringsAsFactors = FALSE, na.strings = c("", "NA"), encoding = "UTF-8")

#' @param p function(...) giving a path under the repository root
#' @param params,locations,shares replacements for the shipped tables, used by the sensitivity script
#' @return list: cfg, bands, shares, locations, params, evidence, secondary, ratios_for(version)
cm_read_inputs <- function(p, params = NULL, locations = NULL, shares = NULL) {
  ref <- function(name) cm_read_table(p("data", "reference", "cost_model", name))
  cfg <- yaml::read_yaml(p("config", "cost_model.yml"))
  iea <- ref("iea_cost_shares.csv")
  iea$source <- "iea_etp_2026"
  if (is.null(shares)) shares <- rbind(iea[c("product", "component", "share", "source")], ref("company_cost_shares.csv")[c("product", "component", "share", "source")])
  if (is.null(locations)) locations <- ref("locations.csv")
  if (is.null(params)) params <- ref("parameters.csv")
  known <- list(locations = unique(shares$product), params = unique(c(shares$product, names(cfg$groups))), economies = c("CHN", names(cfg$economies), vapply(cfg$economies, `[[`, character(1), "class")))
  bad <- cm_problems(shares, locations, params, names(cfg$sources), known)
  if (length(bad)) stop("cost model inputs: ", paste(bad, collapse = "; "))
  # parameters.csv may name a product group, so each product's cost shares are filed under its group
  groups <- c(unlist(lapply(cfg$products, `[[`, "group")), setNames(vapply(cfg$products, `[[`, character(1), "group"), vapply(cfg$products, `[[`, character(1), "shares")))
  groups <- groups[!duplicated(names(groups))]
  list(cfg = cfg, bands = yaml::read_yaml(p("config", "cost_evidence.yml"))$bands, shares = shares, locations = locations, params = params,
       evidence = cm_read_table(p("data", "reference", "cost_evidence", "cost_evidence.csv")), secondary = ref("secondary_checks.csv"),
       ratios_for = function(version) function(product, economy) {
         cm_ratios(locations, economy, function(k) cm_param(params, product, economy, k, groups, cfg$economies), version, product)
       })
}
