# Monthly exports and imports of each technology's HS6 basket for the world's main reporting economies, from the
# UN Comtrade data API (needs COMTRADE_API_KEY), for chart 00d of the trade-fence explainer (global export growth
# since 2020). One call per technology and year: all reporters, partner World, flows X and M, summed across the
# technology's codes by the API (aggregateBy=cmdCode). Files: data/raw/comtrade_world_monthly/<tech>_<year>.json;
# existing files are kept unless OPSI_COMTRADE_REFRESH=true (always refetch the latest year: the newest months fill
# in as countries report).
#
# Usage: Rscript scripts/trade_fence_explainer/fetch_comtrade_world.R [first year] [last year] [technology]
# (one technology per process lets several run in parallel; each call takes a minute or more).

args <- commandArgs(trailingOnly = TRUE)
fa <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
repo_root <- normalizePath(file.path(dirname(sub("^--file=", "", fa[1])), "..", ".."), winslash = "/")
for (f in c("R/utils/supply_chain_stages.R", "R/strategic_position/trade_restrictiveness.R", "R/trade_fence_explainer/trade_overview.R")) source(file.path(repo_root, f))
cfg <- yaml::read_yaml(Sys.getenv("OPSI_TRADE_FENCE_EXPLAINER", file.path(repo_root, "config", "trade_fence_explainer.yml")))
wx <- cfg$world_exports
first <- if (length(args) >= 1) as.integer(args[1]) else wx$first_year
last <- if (length(args) >= 2) as.integer(args[2]) else as.integer(format(Sys.Date(), "%Y"))
key <- Sys.getenv("COMTRADE_API_KEY")
if (!nzchar(key)) stop("COMTRADE_API_KEY is not set.")
refresh <- tolower(Sys.getenv("OPSI_COMTRADE_REFRESH", "false")) %in% c("1", "true", "yes")

master <- utils::read.csv(file.path(repo_root, "data", "reference", "energy_hs6_master.csv"), colClasses = "character")
all_techs <- c("Batteries", "Coal", "Electric Grid", "Electric Vehicles", "Gas", "Geothermal", "Green Hydrogen", "Nuclear", "Oil", "Solar", "Wind")
pc <- tfe_producing_cells(tri_basket_cells(master, all_techs), unlist(cfg$techs))
reporters <- paste(unlist(wx$reporters), collapse = ",")
out_dir <- file.path(repo_root, "data", "raw", "comtrade_world_monthly")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

run_techs <- if (length(args) >= 3) gsub("_", " ", paste(args[-(1:2)], collapse = " ")) else unlist(cfg$techs)
for (tech in run_techs) {
  codes <- paste(sort(unique(pc$hs6[pc$tech == tech])), collapse = ",")
  for (y in first:last) {
    dest <- file.path(out_dir, sprintf("%s_%d.json", gsub(" ", "_", tolower(tech)), y))
    if (file.exists(dest) && !refresh && y < last) next
    periods <- paste(sprintf("%d%02d", y, 1:12), collapse = ",")
    url <- sprintf("https://comtradeapi.un.org/data/v1/get/C/M/HS?reporterCode=%s&period=%s&partnerCode=0&partner2Code=0&flowCode=X,M&customsCode=C00&motCode=0&cmdCode=%s&aggregateBy=cmdCode&includeDesc=false",
                   reporters, periods, codes)
    for (attempt in 1:4) {
      resp <- httr2::request(url) |> httr2::req_headers(`Ocp-Apim-Subscription-Key` = key) |> httr2::req_timeout(180) |>
        httr2::req_error(is_error = function(r) FALSE) |> httr2::req_perform()
      st <- httr2::resp_status(resp)
      if (st == 200) break
      Sys.sleep(5 * attempt)
    }
    if (st != 200) { warning(tech, " ", y, ": HTTP ", st); next }
    writeBin(httr2::resp_body_raw(resp), dest)
    n <- length(jsonlite::fromJSON(dest)$data$period)
    message(sprintf("%s %d: %d records", tech, y, n))
    Sys.sleep(1.2)
  }
}

# China's monthly reports in Comtrade end in December 2024. Mirror data for its later exports: every other reporter's
# imports from China (partner 156), flow M, summed over the technology's codes, from `mirror_first_year`.
# Files: data/raw/comtrade_world_monthly/china_mirror_<tech>_<year>.json.
if (!identical(Sys.getenv("OPSI_SKIP_MIRROR"), "true")) {
  importers <- paste(setdiff(unlist(wx$reporters), 156), collapse = ",")
  for (tech in run_techs) {
    codes <- paste(sort(unique(pc$hs6[pc$tech == tech])), collapse = ",")
    for (y in wx$mirror_first_year:last) {
      dest <- file.path(out_dir, sprintf("china_mirror_%s_%d.json", gsub(" ", "_", tolower(tech)), y))
      if (file.exists(dest) && !refresh && y < last) next
      periods <- paste(sprintf("%d%02d", y, 1:12), collapse = ",")
      url <- sprintf("https://comtradeapi.un.org/data/v1/get/C/M/HS?reporterCode=%s&period=%s&partnerCode=156&partner2Code=0&flowCode=M&customsCode=C00&motCode=0&cmdCode=%s&aggregateBy=cmdCode&includeDesc=false",
                     importers, periods, codes)
      st <- 0
      for (attempt in 1:5) {
        resp <- httr2::request(url) |> httr2::req_headers(`Ocp-Apim-Subscription-Key` = key) |> httr2::req_timeout(240) |>
          httr2::req_error(is_error = function(r) FALSE) |> httr2::req_perform()
        st <- httr2::resp_status(resp)
        if (st == 200) break
        Sys.sleep(10 * attempt)
      }
      if (st != 200) { warning("China mirror ", tech, " ", y, ": HTTP ", st); next }
      writeBin(httr2::resp_body_raw(resp), dest)
      message(sprintf("China mirror %s %d: %d records", tech, y, length(jsonlite::fromJSON(dest)$data$period)))
      Sys.sleep(1.2)
    }
  }
}
