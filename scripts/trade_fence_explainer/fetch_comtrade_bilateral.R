# US bilateral trade by HS6 product and partner, annual, from the UN Comtrade data API (needs COMTRADE_API_KEY), for the
# TRI regression (scripts/trade_fence_explainer/10_tri_regression.R): the US balance with each supplier in each cell of
# the basket. Reporter USA (842), flows X and M, the basket's producing-stage HS6 codes, the partners named in config
# `tri_regression.partners_m49`. Files: data/raw/comtrade_us_bilateral/us_bilateral_<year>_<batch>.json (kept unless
# OPSI_COMTRADE_REFRESH=true).
#
# Usage: Rscript scripts/trade_fence_explainer/fetch_comtrade_bilateral.R [year]

args <- commandArgs(trailingOnly = TRUE)
fa <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
repo_root <- normalizePath(file.path(dirname(sub("^--file=", "", fa[1])), "..", ".."), winslash = "/")
for (f in c("R/utils/supply_chain_stages.R", "R/strategic_position/trade_restrictiveness.R", "R/trade_fence_explainer/trade_overview.R")) source(file.path(repo_root, f))
cfg <- yaml::read_yaml(Sys.getenv("OPSI_TRADE_FENCE_EXPLAINER", file.path(repo_root, "config", "trade_fence_explainer.yml")))
year <- if (length(args) >= 1) as.integer(args[1]) else as.integer(cfg$tri_regression$trade_year)
key <- Sys.getenv("COMTRADE_API_KEY")
if (!nzchar(key)) stop("COMTRADE_API_KEY is not set.")
refresh <- tolower(Sys.getenv("OPSI_COMTRADE_REFRESH", "false")) %in% c("1", "true", "yes")
master <- utils::read.csv(file.path(repo_root, "data", "reference", "energy_hs6_master.csv"), colClasses = "character")
all_techs <- c("Batteries", "Coal", "Electric Grid", "Electric Vehicles", "Gas", "Geothermal", "Green Hydrogen", "Nuclear", "Oil", "Solar", "Wind")
codes <- sort(unique(tfe_producing_cells(tri_basket_cells(master, all_techs), unlist(cfg$techs))$hs6))
partners <- paste(unlist(cfg$tri_regression$partners_m49), collapse = ",")
out_dir <- file.path(repo_root, "data", "raw", "comtrade_us_bilateral")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
batches <- split(codes, ceiling(seq_along(codes) / 60))
for (b in seq_along(batches)) {
  dest <- file.path(out_dir, sprintf("us_bilateral_%d_%02d.json", year, b))
  if (file.exists(dest) && !refresh) next
  url <- sprintf("https://comtradeapi.un.org/data/v1/get/C/A/HS?reporterCode=842&period=%d&partnerCode=%s&partner2Code=0&flowCode=X,M&customsCode=C00&motCode=0&cmdCode=%s&includeDesc=false",
                 year, partners, paste(batches[[b]], collapse = ","))
  st <- 0
  for (attempt in 1:5) {
    resp <- httr2::request(url) |> httr2::req_headers(`Ocp-Apim-Subscription-Key` = key) |> httr2::req_timeout(240) |>
      httr2::req_error(is_error = function(r) FALSE) |> httr2::req_perform()
    st <- httr2::resp_status(resp)
    if (st == 200) break
    Sys.sleep(10 * attempt)
  }
  if (st != 200) { warning("batch ", b, ": HTTP ", st); next }
  writeBin(httr2::resp_body_raw(resp), dest)
  message(sprintf("batch %d (%d codes): %d records", b, length(batches[[b]]), length(jsonlite::fromJSON(dest)$data$period)))
  Sys.sleep(1.5)
}
