# Political profile, step 1: geography reference tables for scripts/67 (docs/portfolio/POLITICAL_PROFILE.md).
# Places battery plants (research/pipeline_plants.csv) and EV assembly plants (data/raw/political/ev_assembly_plants.csv,
# optional) in 119th-Congress districts, and records the party of each House member and each state's senators.
#
# Inputs (data/raw/political/, git-ignored; download commands in docs/portfolio/POLITICAL_PROFILE.md):
#   cd119/cb_2024_us_cd119_500k.shp   Census cartographic boundaries, 119th Congress (public domain)
#   place/cb_2024_us_place_500k.shp   Census places 2024 (public domain)
#   county/cb_2024_us_county_500k.shp Census counties 2024 (public domain; fallback for "X County" sites)
#   legislators-current.csv           unitedstates/congress-legislators (CC0)
#   state_allocation.csv              EV, storage and EV-production shares by state (research/political_allocation_data.md)
# Writes config/portfolio/pilot_us/political/: plant_sites.csv, ev_plant_sites.csv, districts.csv, states.csv,
#   state_allocation.csv (copied), geocode_report.csv (sites not placed in a district).
#
# Usage: Rscript scripts/66_build_political_geo.R

repo_root <- local({
  fa <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  starts <- c(if (length(fa)) dirname(sub("^--file=", "", fa[1])), getwd())
  for (start in starts) {
    d <- normalizePath(start, winslash = "/", mustWork = FALSE)
    repeat { if (dir.exists(file.path(d, "R", "portfolio"))) return(d); if (dirname(d) == d) break; d <- dirname(d) }
  }
  stop("Cannot find the repo root.")
})
raw <- Sys.getenv("OPSI_POLITICAL_RAW", file.path(repo_root, "data", "raw", "political"))
out <- file.path(repo_root, "config", "portfolio", "pilot_us", "political"); dir.create(out, recursive = TRUE, showWarnings = FALSE)
suppressMessages(library(sf)); sf::sf_use_s2(FALSE)
# unincorporated sites and county subdivisions that are not Census places: (plant id, state) -> county (site_aliases.csv)
al_f <- file.path(out, "site_aliases.csv")
aliases <- if (file.exists(al_f)) utils::read.csv(al_f, stringsAsFactors = FALSE) else data.frame(id = character(0), state = character(0), county = character(0))

need <- c(cd = file.path(raw, "cd119", "cb_2024_us_cd119_500k.shp"), place = file.path(raw, "place", "cb_2024_us_place_500k.shp"),
          leg = file.path(raw, "legislators-current.csv"))
miss <- need[!file.exists(need)]; if (length(miss)) stop("missing inputs: ", paste(miss, collapse = ", "))
fips <- unique(tigris::fips_codes[, c("state", "state_code")])
cd <- sf::st_read(need[["cd"]], quiet = TRUE)
cd$state <- fips$state[match(cd$STATEFP, fips$state_code)]; cd$district <- cd$CD119FP
cd <- cd[!cd$district %in% c("ZZ", "98"), ]   # water, non-voting delegates (DC 98 kept separately below)
place <- sf::st_read(need[["place"]], quiet = TRUE)
cty_f <- file.path(raw, "county", "cb_2024_us_county_500k.shp")
county <- if (file.exists(cty_f)) sf::st_read(cty_f, quiet = TRUE) else NULL

norm <- function(x) tolower(gsub("[^a-z ]", "", tolower(trimws(gsub("\\(.*\\)", "", x)))))
# place a (city, state) in a district: place polygon point-on-surface, else county; NA district if neither matches
geocode <- function(city, st) {
  st <- toupper(trimws(st)); c0 <- trimws(sub(",.*$", "", city))
  if (!nzchar(c0) || is.na(c0)) return(list(district = NA_character_, by = "no city", county = NA_character_))
  pt <- NULL; by <- NA_character_
  if (grepl("county", c0, ignore.case = TRUE) && !is.null(county)) {
    hit <- county[county$STUSPS == st & norm(county$NAME) == norm(sub("\\s*county.*$", "", c0, ignore.case = TRUE)), ]
    if (nrow(hit)) { pt <- suppressWarnings(sf::st_point_on_surface(sf::st_geometry(hit)[1])); by <- "county" }
  }
  if (is.null(pt)) {
    hit <- place[place$STUSPS == st & norm(place$NAME) == norm(c0), ]
    if (nrow(hit)) { pt <- suppressWarnings(sf::st_point_on_surface(sf::st_geometry(hit)[1])); by <- "place" }
  }
  if (is.null(pt)) return(list(district = NA_character_, by = "unmatched", county = NA_character_))
  pt <- sf::st_transform(sf::st_sfc(pt, crs = sf::st_crs(place)), sf::st_crs(cd))
  j <- suppressMessages(sf::st_intersects(pt, cd[cd$state == st, ]))[[1]]
  # county (5-digit FIPS), for local labour-market data (scripts/82)
  cf <- NA_character_
  if (!is.null(county)) { cs <- county[county$STUSPS == st, ]; q <- suppressMessages(sf::st_intersects(sf::st_transform(pt, sf::st_crs(cs)), cs))[[1]]; if (length(q)) cf <- as.character(cs$GEOID[q[1]]) }
  list(district = if (length(j)) cd$district[cd$state == st][j[1]] else NA_character_, by = by, county = cf)
}

# --- battery plants: split "NC/TN" sites in half; "various" stays state-unknown --------------------------------------
pp <- utils::read.csv(file.path(repo_root, "outputs", "portfolio", "pilot_us", "battery_chain", "research", "pipeline_plants.csv"), stringsAsFactors = FALSE)
wcol <- intersect(c("exp_out_2035_central", "exp_out_2030_central", "nameplate_model"), names(pp))[1]
rows <- list(); rep_rows <- list()
for (i in seq_len(nrow(pp))) {
  sts <- strsplit(pp$state[i], "/")[[1]]; w <- suppressWarnings(as.numeric(pp[[wcol]][i])); if (is.na(w)) w <- 0
  chem <- ifelse(grepl("lfp", pp$chem_group[i], ignore.case = TRUE), "lfp", ifelse(grepl("nmc|nca", pp$chem_group[i], ignore.case = TRUE), "nmc", NA))
  for (st in sts) {
    if (!nchar(st) == 2) { rep_rows[[length(rep_rows) + 1]] <- data.frame(kind = "battery", id = pp$plant_id[i], city = pp$city[i], state = st, matched_by = "state not usable"); next }
    ak <- which(aliases$id == pp$plant_id[i] & aliases$state == st)
    g <- geocode(if (length(ak)) paste(aliases$county[ak[1]], "County") else if (st == "NC" && grepl("Gaston County", pp$city[i])) "Gaston County" else pp$city[i], st)
    rows[[length(rows) + 1]] <- data.frame(plant_id = pp$plant_id[i], stage = pp$stage[i], chem = chem, company = pp$company[i], city = pp$city[i],
                                           state = st, district = g$district, county_fips = g$county, matched_by = g$by, weight = w / length(sts), status = pp$status[i])
    if (is.na(g$district)) rep_rows[[length(rep_rows) + 1]] <- data.frame(kind = "battery", id = pp$plant_id[i], city = pp$city[i], state = st, matched_by = g$by)
  }
}
sites <- do.call(rbind, rows)
utils::write.csv(sites, file.path(out, "plant_sites.csv"), row.names = FALSE, na = "")

# --- EV assembly plants (optional input) -------------------------------------------------------------------------------
evf <- file.path(raw, "ev_assembly_plants.csv")
if (file.exists(evf)) {
  ev <- utils::read.csv(evf, stringsAsFactors = FALSE)
  g <- lapply(seq_len(nrow(ev)), function(i) { ak <- which(aliases$id == ev$plant[i] & aliases$state == ev$state[i])
    geocode(if (length(ak)) paste(aliases$county[ak[1]], "County") else ev$city[i], ev$state[i]) })
  ev$district <- vapply(g, `[[`, character(1), "district"); ev$matched_by <- vapply(g, `[[`, character(1), "by")
  utils::write.csv(ev, file.path(out, "ev_plant_sites.csv"), row.names = FALSE, na = "")
  bad <- ev[is.na(ev$district), , drop = FALSE]
  if (nrow(bad)) rep_rows[[length(rep_rows) + 1]] <- data.frame(kind = "ev_assembly", id = bad$plant, city = bad$city, state = bad$state, matched_by = bad$matched_by)
}
if (file.exists(file.path(raw, "state_allocation.csv"))) file.copy(file.path(raw, "state_allocation.csv"), file.path(out, "state_allocation.csv"), overwrite = TRUE)

# --- members: party of each House seat (vacant if none) and senators by party -------------------------------------------
leg <- utils::read.csv(need[["leg"]], stringsAsFactors = FALSE)
pty <- function(p) ifelse(p == "Democrat", "D", ifelse(p == "Republican", "R", "I"))
hs <- leg[leg$type == "rep", ]; hs$district <- sprintf("%02d", as.integer(hs$district))
dd <- unique(sf::st_drop_geometry(cd)[, c("state", "district")])
dd$party <- pty(hs$party[match(paste(dd$state, dd$district), paste(hs$state, hs$district))])
dd$member <- hs$full_name[match(paste(dd$state, dd$district), paste(hs$state, hs$district))]
dd$party[is.na(dd$member)] <- "vacant"
utils::write.csv(dd[order(dd$state, dd$district), ], file.path(out, "districts.csv"), row.names = FALSE, na = "")
sn <- leg[leg$type == "sen", ]
ss <- data.frame(state = sort(unique(c(dd$state, "DC"))))
for (p in c("D", "R", "I")) ss[[paste0("senators_", tolower(p))]] <- vapply(ss$state, function(s) sum(pty(sn$party[sn$state == s]) == p), numeric(1))
utils::write.csv(ss, file.path(out, "states.csv"), row.names = FALSE)

rep <- if (length(rep_rows)) do.call(rbind, rep_rows) else data.frame(kind = character(0), id = character(0), city = character(0), state = character(0), matched_by = character(0))
utils::write.csv(rep, file.path(out, "geocode_report.csv"), row.names = FALSE, na = "")
cat(sprintf("Placed %d of %d battery sites in a district; %d House seats (%d vacant); unmatched listed in geocode_report.csv\n",
            sum(!is.na(sites$district)), nrow(sites), nrow(dd), sum(dd$party == "vacant")))
