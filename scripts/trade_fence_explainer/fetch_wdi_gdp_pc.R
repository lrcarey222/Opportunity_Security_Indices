# GDP per capita (current USD, World Bank WDI NY.GDP.PCAP.CD) of the TRI regression's policy units, for the check of
# whether "reciprocity" (a partner's tariff on US goods) stands in for development level. Writes
# data/reference/trade_fence_explainer/regression/partner_gdp_per_capita.csv (EU: the EU aggregate, EUU). Taiwan is not
# in WDI (left out). World Bank API v2, no key.
#
# Usage: Rscript scripts/trade_fence_explainer/fetch_wdi_gdp_pc.R

fa <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
repo_root <- normalizePath(file.path(dirname(sub("^--file=", "", fa[1])), "..", ".."), winslash = "/")
cfg <- yaml::read_yaml(Sys.getenv("OPSI_TRADE_FENCE_EXPLAINER", file.path(repo_root, "config", "trade_fence_explainer.yml")))
rc <- cfg$tri_regression
units <- setdiff(unique(ifelse(unlist(rc$partners_iso3) %in% unlist(rc$eu_members), "EU", unlist(rc$partners_iso3))), "TWN")
codes <- c(setdiff(units, "EU"), "EUU")
url <- sprintf("https://api.worldbank.org/v2/country/%s/indicator/NY.GDP.PCAP.CD?date=2022:2024&format=json&per_page=500",
               paste(codes, collapse = ";"))
resp <- httr2::request(url) |> httr2::req_timeout(90) |> httr2::req_retry(max_tries = 3) |> httr2::req_perform()
j <- jsonlite::fromJSON(httr2::resp_body_string(resp))
x <- j[[2]]
w <- data.frame(code = x$countryiso3code, year = as.integer(x$date), gdp_pc = x$value, stringsAsFactors = FALSE)
w$unit <- ifelse(w$code == "EUU", "EU", w$code)
w <- w[!is.na(w$gdp_pc), ]
latest <- do.call(rbind, lapply(split(w, w$unit), function(z) z[which.max(z$year), c("unit", "year", "gdp_pc")]))
latest$source <- paste("World Bank WDI, NY.GDP.PCAP.CD (GDP per capita, current US$),", sub("&format.*", "", url))
latest$access_date <- format(Sys.Date())
out <- file.path(repo_root, "data", "reference", "trade_fence_explainer", "regression", "partner_gdp_per_capita.csv")
utils::write.csv(latest[order(latest$unit), ], out, row.names = FALSE)
message("Wrote ", nrow(latest), " units to ", out, "; missing: ", paste(setdiff(units, latest$unit), collapse = ", "))
