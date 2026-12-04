# US pilot: list the US GTA NIPO measures (counted, in force) that the six-stage NIPO layer links to Batteries, Solar or
# Electric Grid cells, with title, type, level and subsidy size, for the screen in ips_us_pilot_nipo_screen.py.
#
# Inputs (paths from the environment, no defaults inside the repo):
#   OPSI_NIPO_PROCESSED_DIR  a data/processed folder holding nipo_stage_measures_tbl.rds and nipo_stage_links_tbl.rds
#                            (scripts/11 output)
#   OPSI_NIPO_RAW            the GTA NIPO extract the layer was built from (e.g. "GTA NIPO - October 2026.xlsx")
#   OPSI_NIPO_TITLES_OUT     output CSV
#   OPSI_IPS_TECHS           optional; semicolon-separated technologies (default the pilot three: "Batteries;Solar;Electric Grid")
#   OPSI_IPS_ISO3            optional; the implementing country (default USA)
# Usage: Rscript scripts/utils/ips_us_pilot_nipo_extract.R

suppressMessages(library(dplyr))
need <- function(v) { x <- Sys.getenv(v); if (!nzchar(x)) stop(v, " is not set"); x }
pd <- need("OPSI_NIPO_PROCESSED_DIR"); raw_path <- need("OPSI_NIPO_RAW"); out <- need("OPSI_NIPO_TITLES_OUT")
techs <- strsplit(Sys.getenv("OPSI_IPS_TECHS", "Batteries;Solar;Electric Grid"), ";", fixed = TRUE)[[1]]

m <- readRDS(file.path(pd, "nipo_stage_measures_tbl.rds"))
l <- readRDS(file.path(pd, "nipo_stage_links_tbl.rds"))
iso <- Sys.getenv("OPSI_IPS_ISO3", "USA")
ua <- m %>% filter(iso3 == iso, counted, active_at_as_of)
lk <- l %>% semi_join(ua, by = "intervention_id") %>% filter(tech %in% techs)
raw <- readxl::read_excel(raw_path)
raw <- raw[raw$`Entry ID` %in% unique(lk$intervention_id), ]
raw$cells <- vapply(as.character(raw$`Entry ID`), function(id) {
  x <- lk[lk$intervention_id == id, ]
  paste(unique(paste(x$tech, x$supply_chain, sep = "|")), collapse = "; ")
}, character(1))
o <- raw[order(raw$`GTA Intervention Type`, raw$Title),
         c("Entry ID", "State Act ID", "GTA Intervention Type", "Level of Government Implementation", "Title",
           "Size of Subsidy (USD Million)", "cells")]
utils::write.csv(o, out, row.names = FALSE)
message(nrow(o), " ", iso, " NIPO measures linked to ", paste(techs, collapse = ", "), " -> ", out)
