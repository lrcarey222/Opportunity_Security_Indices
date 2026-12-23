# Industrial Capability Space: US battery supply-chain facility table (pure helpers; no IO).
#
# Builds the rows of data/capability_space/curated/us_battery_chain_facilities.csv from tracked OSI battery-chain
# research files (outputs/portfolio/pilot_us/battery_chain/research/) and the curated cell-plant ownership table:
#   pipeline_plants.csv            primary record for lithium chemicals, CAM, pCAM, anode material and cells
#   naatbatt_components.csv        NAATBatt/NLR electrolyte, separator and foil rows (US rows only; new records)
#   naatbatt_locations.csv         coordinates for pipeline plants (attributes only, never new records)
#   pcam_lfp_plants.csv            US rows are cross-references to pipeline rows (never new records)
#   lithium_ownership_projects.csv US rows are cross-references to pipeline rows (never new records)
#   us_battery_cell_plants_ownership.csv  cell rows reference its plant_id; operator / owner / owner HQ are taken
#                                  from it so the two curated tables cannot disagree (tests check this)
# The table is a set of reference records, not observations: capacities keep the source's own unit and are never
# summed across units, statuses and owners are copied, not inferred, and a value absent from every input is NA.
# Stage ids follow the module's eight battery supply-chain stages (CS_BF_STAGES).

CS_BF_STAGES <- data.frame(
  stage_id = sprintf("BSC-S%d", 1:8),
  stage_name = c("mining_extraction", "refining_conversion", "components_materials", "cell_manufacturing",
                 "modules_packs_bms", "end_uses", "recycling_recovery", "production_equipment"),
  scope = c("Li, Ni, Co, Mn and natural graphite ores and concentrates",
            "lithium chemicals; Ni/Co/Mn intermediates and sulphates; EMD; purified or spherical graphite",
            "pCAM/CAM, anode active material, electrolyte salts and solvents, separators, Cu/Al foil, binders, cans/casings",
            "cell manufacturing",
            "modules, packs and battery management systems",
            "end uses (EV, stationary storage)",
            "recycling and recovery",
            "production equipment (electrode coating/drying, calendering, cell assembly, formation/test)"),
  stringsAsFactors = FALSE)

# Facility statuses. pipeline_plants.csv uses the first seven; NAATBatt uses operating / construction / planned.
# NAATBatt 'planned' is kept as its own value: its definition is not documented in the tracked files and is not
# assumed to equal the pipeline's 'announced' or 'pre_fid'.
CS_BF_STATUS <- c("operating", "ramping", "under_construction", "pre_fid", "announced", "planned", "paused", "cancelled")
CS_BF_NAATBATT_STATUS <- c(operating = "operating", construction = "under_construction", planned = "planned")

CS_BF_COLUMNS <- c(
  "facility_id", "stage", "stages_covered", "segment", "product", "operator", "ultimate_owner", "owner_hq_iso3",
  "owner_hq_basis", "chinese_link", "state", "city", "lat", "lon", "location_precision", "naatbatt_city_differs",
  "status", "status_source", "status_as_of", "online_year", "online_year_basis", "capacity_value", "capacity_unit",
  "capacity_gcim_flag", "gcim_facility_id", "recycled_feed", "record_type", "site_group", "cell_plant_id", "also_in",
  "data_licence", "source_file", "source_row_id", "source_tag", "source_detail", "notes")

CS_BF_RESEARCH_DIR <- "outputs/portfolio/pilot_us/battery_chain/research"
CS_BF_CELL_TABLE <- "data/capability_space/curated/us_battery_cell_plants_ownership.csv"

# pipeline_plants.csv stage -> facility stage and segment.
CS_BF_PIPELINE_STAGE <- c(lithium = "BSC-S2", cam = "BSC-S3", pcam = "BSC-S3", anode = "BSC-S3", cells = "BSC-S4")
CS_BF_PIPELINE_SEGMENT <- c(lithium = "lithium_chemicals", cam = "cathode_active_material", pcam = "precursor_cam",
                            anode = "anode_active_material", cells = "cells")

# Plant-level stage overrides (documented in the README): the product is recovered from recycled feed.
CS_BF_STAGE_OVERRIDES <- data.frame(
  plant_id = "L03", stage = "BSC-S7",
  reason = "pipeline product 'lithium carbonate (recycled)' with status note 'recycled feed': recovery from recycled material",
  stringsAsFactors = FALSE)

# Records that are not one facility (pipeline rows that bundle several sites or projects). Their NAATBatt
# coordinates locate only one of the sites, so they are left blank.
CS_BF_RECORD_TYPE <- c(L09 = "multi_site", L16 = "aggregate_of_projects")

# Inconsistencies inside a source row, kept as found and flagged in notes (not corrected here).
CS_BF_SOURCE_CONFLICTS <- c(
  C33 = paste("Source-row conflict: stage 'cells' and product 'LFP cells', but the status note describes a cathode/anode",
              "materials project; naatbatt_locations.csv matches it to NAATBatt row 4049. Kept as cells, as in the source; check before use"))

# Lithium product text that names on-site extraction (brine, clay, DLE, geothermal, produced water): such projects
# also cover BSC-S1. Projects without one of these words get BSC-S2 only, which understates S1 (README).
CS_BF_EXTRACTION_PATTERN <- "brine|clay|\\bDLE\\b|geothermal|produced[- ]water"

# Hand crosswalk of the US rows of the two secondary files to pipeline plant ids (README, de-duplication rule 2).
# pcam_lfp_plants.csv has no id column: its key is stage|country|site. Every US row must appear here.
CS_BF_SECONDARY_XREF <- data.frame(
  source_file = c(rep("pcam_lfp_plants.csv", 7), rep("lithium_ownership_projects.csv", 5)),
  source_key = c("pcam|USA|Hopkinsville KY (Apex 1)", "pcam|USA|Hopkinsville KY (CAM part)",
                 "pcam|USA|McCarran NV / Ridgeville SC", "lfp_cam|USA|St. Louis MO", "lfp_cam|USA|Muskegon MI (reported)",
                 "lfp_cam|USA|Denver NC", "lfp_cam|USA|SC / MI",
                 "US-SILVERPEAK", "US-BESSEMER", "US-TESLA", "US-THACKER", "US-SWA"),
  plant_ids = c("P01", "M07", "M03;M04", "M08", "M11", "M09", "M10;M11", "L01", "L02", "L04", "L05", "L06"),
  basis = c("same site and project (Ascend Apex 1 pCAM)", "same site; CAM line of Apex 1",
            "Redwood integrated cathode sites (pCAM step inside the CAM plants)", "same project (ICL St. Louis)",
            "same project (Mitra Chem, Muskegon)", "same project (Green New Energy Materials, Denver NC)",
            "GCIM F000414 (SC 50 kt) = M10; GCIM F000346 (MI 15 kt) = M11 Mitra Chem (naatbatt.md update)",
            "same project (GCIM F000449)", "same project (GCIM F000463)", "same project (Tesla Robstown)",
            "same project (GCIM F000462)", "same project (GCIM F000472)"),
  stringsAsFactors = FALSE)

# NAATBatt hq_country labels -> ISO3 (only labels present in the tracked extract; unknown labels stay NA and are
# reported by cs_bf_validate()).
CS_BF_COUNTRY_ISO3 <- c("US" = "USA", "USA" = "USA", "Republic of Korea" = "KOR", "South Korea" = "KOR",
                        "China" = "CHN", "Japan" = "JPN", "Taiwan" = "TWN", "Sweden" = "SWE", "UK" = "GBR",
                        "France" = "FRA", "Canada" = "CAN", "Germany" = "DEU")

CS_BF_LICENCE <- c(
  osi = "osi_curation",
  osi_gcim = "osi_curation;gcim_terms_unsettled",
  naatbatt = "naatbatt_free_with_notice")

# ---- small utilities ---------------------------------------------------------------------------------------------
cs_bf_blank <- function(x) { x <- as.character(x); x[!is.na(x) & !nzchar(trimws(x))] <- NA_character_; x }

cs_bf_squish <- function(x) { x <- gsub("\\s+", " ", as.character(x)); x <- trimws(x); x[x %in% ""] <- NA_character_; x }

# Number as plain text (no scientific notation, no trailing zeros); NA stays NA.
cs_bf_num_text <- function(x) {
  v <- suppressWarnings(as.numeric(cs_bf_blank(x)))
  out <- rep(NA_character_, length(v))
  ok <- !is.na(v)
  out[ok] <- vapply(v[ok], function(z) format(z, scientific = FALSE, drop0trailing = TRUE, trim = TRUE, digits = 15),
                    character(1))
  out
}

# Multi-owner codes are written 'USA/KOR' in the pipeline file; the curated tables use ';'. 'UNK' = unidentified.
cs_bf_iso3_list <- function(x) {
  x <- cs_bf_blank(x)
  x <- gsub("\\s*/\\s*", ";", x)
  x[x %in% c("UNK", "unknown")] <- NA_character_
  x
}

cs_bf_country_iso3 <- function(x) {
  x <- cs_bf_blank(x)
  out <- unname(CS_BF_COUNTRY_ISO3[x])
  out[is.na(x)] <- NA_character_
  out
}

# Normalised operator name for site grouping: lower case, parenthetical text and legal-form words dropped.
cs_bf_norm_company <- function(x) {
  x <- tolower(as.character(x))
  x <- gsub("\\([^)]*\\)", " ", x)
  x <- gsub("[^a-z0-9 ]", " ", x)
  x <- gsub("\\b(llc|inc|co|ltd|corp|corporation|company|international|america|usa)\\b", " ", x)
  trimws(gsub("\\s+", " ", x))
}

# Rows sharing normalised operator + city + state (phases, expansions, multi-product sites). This is a grouping aid
# for counting, not a verified site identity.
cs_bf_site_group <- function(operator, city, state) {
  paste(cs_bf_norm_company(operator), tolower(ifelse(is.na(city), "", city)), ifelse(is.na(state), "", state),
        sep = "|")
}

# ---- builders ----------------------------------------------------------------------------------------------------
# pipeline_plants.csv rows (all character) -> facility records. `own` = us_battery_cell_plants_ownership.csv;
# `loc` = naatbatt_locations.csv. Both read as character.
cs_bf_from_pipeline <- function(pp, own, loc) {
  pp <- as.data.frame(pp, stringsAsFactors = FALSE)
  bad <- setdiff(unique(pp$stage), names(CS_BF_PIPELINE_STAGE))
  if (length(bad)) stop("Unknown pipeline stage(s): ", paste(bad, collapse = ", "))
  bad <- setdiff(unique(pp$status), CS_BF_STATUS)
  if (length(bad)) stop("Unknown pipeline status(es): ", paste(bad, collapse = ", "))
  if (anyDuplicated(pp$plant_id)) stop("Duplicate plant_id in pipeline_plants.csv")
  n <- nrow(pp)
  stage <- unname(CS_BF_PIPELINE_STAGE[pp$stage])
  ov <- match(pp$plant_id, CS_BF_STAGE_OVERRIDES$plant_id)
  stage[!is.na(ov)] <- CS_BF_STAGE_OVERRIDES$stage[ov[!is.na(ov)]]
  extraction <- pp$stage == "lithium" & grepl(CS_BF_EXTRACTION_PATTERN, pp$product, ignore.case = TRUE)
  covered <- ifelse(extraction, paste("BSC-S1", stage, sep = ";"), stage)
  covered[!is.na(ov)] <- paste(stage[!is.na(ov)], "BSC-S2", sep = ";")

  gcim_id <- cs_bf_blank(pp$gcim_facility_id)
  tag_gcim <- grepl("GCIM", pp$tag, fixed = TRUE)
  gcim_flag <- ifelse(tag_gcim, "tag_cites_gcim", ifelse(!is.na(gcim_id), "gcim_match_only", "none"))

  rec_type <- ifelse(pp$plant_id %in% names(CS_BF_RECORD_TYPE), CS_BF_RECORD_TYPE[pp$plant_id], "facility")
  state <- cs_bf_blank(pp$state)
  state[!is.na(state) & state == "various"] <- NA_character_
  state <- gsub("\\s*/\\s*", ";", state)

  out <- data.frame(
    facility_id = paste0("USBF-PL-", pp$plant_id), stage = stage, stages_covered = covered,
    segment = unname(CS_BF_PIPELINE_SEGMENT[pp$stage]), product = cs_bf_blank(pp$product),
    operator = cs_bf_blank(pp$company), ultimate_owner = NA_character_,
    owner_hq_iso3 = cs_bf_iso3_list(pp$owner_country),
    owner_hq_basis = "pipeline_plants.csv owner_country",
    chinese_link = cs_bf_blank(pp$chinese_link), state = state, city = cs_bf_blank(pp$city),
    lat = NA_character_, lon = NA_character_, location_precision = NA_character_, naatbatt_city_differs = NA_character_,
    status = pp$status, status_source = pp$status,
    status_as_of = "2026-12 (pipeline.md 2026-12-11; NAATBatt-based edits 2026-12-13)",
    online_year = cs_bf_blank(pp$online_year), online_year_basis = NA_character_,
    capacity_value = cs_bf_num_text(pp$nameplate), capacity_unit = cs_bf_blank(pp$unit),
    capacity_gcim_flag = gcim_flag, gcim_facility_id = gcim_id,
    recycled_feed = ifelse(grepl("recycled", paste(pp$product, pp$status_note), ignore.case = TRUE), "yes", NA_character_),
    record_type = unname(rec_type), site_group = NA_character_, cell_plant_id = NA_character_, also_in = NA_character_,
    data_licence = ifelse(gcim_flag == "none", CS_BF_LICENCE[["osi"]], CS_BF_LICENCE[["osi_gcim"]]),
    source_file = file.path(CS_BF_RESEARCH_DIR, "pipeline_plants.csv"), source_row_id = pp$plant_id,
    source_tag = cs_bf_blank(pp$tag), source_detail = cs_bf_blank(pp$source), notes = cs_bf_squish(pp$status_note),
    stringsAsFactors = FALSE)
  out$owner_hq_basis[is.na(out$owner_hq_iso3)] <- "pipeline_plants.csv owner_country (UNK: owner not identified)"
  out$online_year_basis <- ifelse(is.na(out$online_year), NA_character_,
                                  ifelse(out$status %in% c("operating", "ramping"), "start_year_in_source", "expected_year_in_source"))
  ovn <- !is.na(ov)
  out$notes[ovn] <- cs_bf_squish(paste0(ifelse(is.na(out$notes[ovn]), "", paste0(out$notes[ovn], ". ")),
                                         "Stage override: ", CS_BF_STAGE_OVERRIDES$reason[ov[ovn]]))

  # Locations (NAATBatt coordinates matched to pipeline plants in naatbatt_locations.csv).
  if (!is.null(loc) && nrow(loc)) {
    loc <- as.data.frame(loc, stringsAsFactors = FALSE)
    if (anyDuplicated(loc$plant_id)) stop("Duplicate plant_id in naatbatt_locations.csv")
    m <- match(pp$plant_id, loc$plant_id)
    has <- !is.na(m)
    out$lat[has] <- cs_bf_blank(loc$lat[m[has]]); out$lon[has] <- cs_bf_blank(loc$lon[m[has]])
    prec <- cs_bf_blank(loc$precision[m[has]]); prec[!is.na(prec) & prec == "none"] <- NA_character_
    out$location_precision[has] <- prec
    out$naatbatt_city_differs[has] <- toupper(cs_bf_blank(loc$site_differs[m[has]]))
    agg <- out$record_type != "facility" & !is.na(out$lat)
    out$notes[agg] <- cs_bf_squish(paste0(ifelse(is.na(out$notes[agg]), "", paste0(out$notes[agg], ". ")),
                                          "Coordinates not given: the record covers several sites and NAATBatt locates only one"))
    out$lat[agg] <- NA_character_; out$lon[agg] <- NA_character_; out$location_precision[agg] <- NA_character_
    out$data_licence[has & !is.na(out$lat)] <- paste(out$data_licence[has & !is.na(out$lat)], CS_BF_LICENCE[["naatbatt"]], sep = ";")
  }
  cf <- pp$plant_id %in% names(CS_BF_SOURCE_CONFLICTS)
  out$notes[cf] <- cs_bf_squish(paste0(ifelse(is.na(out$notes[cf]), "", paste0(out$notes[cf], ". ")),
                                       CS_BF_SOURCE_CONFLICTS[pp$plant_id[cf]]))

  # Cells: reference the curated ownership table and take operator / owner / owner HQ / Chinese link from it.
  if (!is.null(own) && nrow(own)) {
    own <- as.data.frame(own, stringsAsFactors = FALSE)
    if (anyDuplicated(own$pipeline_plant_id)) stop("Duplicate pipeline_plant_id in the cell ownership table")
    m <- match(pp$plant_id, own$pipeline_plant_id)
    has <- !is.na(m) & pp$stage == "cells"
    out$cell_plant_id[has] <- own$plant_id[m[has]]
    out$operator[has] <- cs_bf_blank(own$operator[m[has]])
    out$ultimate_owner[has] <- cs_bf_blank(own$ultimate_owner[m[has]])
    out$owner_hq_iso3[has] <- cs_bf_blank(own$owner_hq_iso3[m[has]])
    out$owner_hq_basis[has] <- "us_battery_cell_plants_ownership.csv owner_hq_iso3"
    out$chinese_link[has] <- cs_bf_blank(own$chinese_link[m[has]])
    out$notes[has] <- cs_bf_squish(paste0(ifelse(is.na(out$notes[has]), "", paste0(out$notes[has], ". ")),
                                          "Ownership columns from ", own$plant_id[m[has]], " (status there: ",
                                          own$status_dec2026[m[has]], ")"))
    miss <- pp$stage == "cells" & is.na(m)
    out$notes[miss] <- cs_bf_squish(paste0(ifelse(is.na(out$notes[miss]), "", paste0(out$notes[miss], ". ")),
                                           "Not in us_battery_cell_plants_ownership.csv; operator and owner HQ as in pipeline_plants.csv"))
  }
  out
}

# naatbatt_components.csv rows (all character) -> facility records for US rows (electrolyte, separator, foil).
cs_bf_from_naatbatt_components <- function(nb) {
  nb <- as.data.frame(nb, stringsAsFactors = FALSE)
  nb <- nb[nb$country %in% c("US", "USA"), , drop = FALSE]
  if (anyDuplicated(nb$naat_id)) stop("Duplicate naat_id in naatbatt_components.csv")
  bad <- setdiff(unique(nb$status), names(CS_BF_NAATBATT_STATUS))
  if (length(bad)) stop("Unknown NAATBatt status(es): ", paste(bad, collapse = ", "))
  seg <- c(electrolyte = "electrolyte", separator = "separator", foil = "current_collector_foil")
  bad <- setdiff(unique(nb$stage), names(seg))
  if (length(bad)) stop("Unknown NAATBatt component stage(s): ", paste(bad, collapse = ", "))
  hq <- cs_bf_blank(nb$hq_country)
  data.frame(
    facility_id = paste0("USBF-NB-", nb$naat_id), stage = "BSC-S3", stages_covered = "BSC-S3",
    segment = unname(seg[nb$stage]), product = nb$stage, operator = cs_bf_squish(nb$company), ultimate_owner = NA_character_,
    owner_hq_iso3 = cs_bf_country_iso3(hq),
    owner_hq_basis = ifelse(is.na(hq), "NAATBatt hq_country blank",
                            paste0("NAATBatt hq_country '", hq, "' (HQ country only; no ownership data in NAATBatt)")),
    chinese_link = NA_character_, state = cs_bf_blank(nb$state), city = cs_bf_blank(nb$city),
    lat = NA_character_, lon = NA_character_, location_precision = NA_character_, naatbatt_city_differs = NA_character_,
    status = unname(CS_BF_NAATBATT_STATUS[nb$status]), status_source = nb$status,
    status_as_of = paste0("NAATBatt database current as of 2026-09-22; row QC year ", ifelse(is.na(cs_bf_blank(nb$qc_year)), "not given", nb$qc_year)),
    online_year = NA_character_, online_year_basis = NA_character_,
    capacity_value = cs_bf_num_text(nb$capacity), capacity_unit = cs_bf_blank(nb$units),
    capacity_gcim_flag = "none", gcim_facility_id = NA_character_, recycled_feed = NA_character_,
    record_type = "facility", site_group = NA_character_, cell_plant_id = NA_character_, also_in = NA_character_,
    data_licence = CS_BF_LICENCE[["naatbatt"]],
    source_file = file.path(CS_BF_RESEARCH_DIR, "naatbatt_components.csv"), source_row_id = nb$naat_id,
    source_tag = NA_character_, source_detail = "NAATBatt/NLR Lithium-Ion Battery Supply Chain Database (Sept 2026), components sheet",
    notes = cs_bf_squish(nb$notes), stringsAsFactors = FALSE)
}

# Key of a pcam_lfp_plants.csv row.
cs_bf_pcam_key <- function(pcam) paste(pcam$stage, pcam$country, pcam$site, sep = "|")

# Attach the US rows of pcam_lfp_plants.csv and lithium_ownership_projects.csv to the pipeline records they
# duplicate (also_in, recycled_feed, ultimate_owner for lithium). Stops if a US row is not in the crosswalk.
cs_bf_apply_xrefs <- function(fac, pcam, lith, xref = CS_BF_SECONDARY_XREF) {
  pcam <- as.data.frame(pcam, stringsAsFactors = FALSE); lith <- as.data.frame(lith, stringsAsFactors = FALSE)
  pu <- pcam[pcam$country == "USA", , drop = FALSE]
  lu <- lith[lith$country == "USA", , drop = FALSE]
  pk <- cs_bf_pcam_key(pu)
  miss <- c(setdiff(pk, xref$source_key[xref$source_file == "pcam_lfp_plants.csv"]),
            setdiff(lu$project_id, xref$source_key[xref$source_file == "lithium_ownership_projects.csv"]))
  if (length(miss)) stop("US rows not in CS_BF_SECONDARY_XREF (add them or a new record): ", paste(miss, collapse = ", "))
  stale <- c(setdiff(xref$source_key[xref$source_file == "pcam_lfp_plants.csv"], pk),
             setdiff(xref$source_key[xref$source_file == "lithium_ownership_projects.csv"], lu$project_id))
  if (length(stale)) stop("Crosswalk keys not found in the secondary files: ", paste(stale, collapse = ", "))
  add_note <- function(cur, txt) ifelse(is.na(cur), txt, paste(cur, txt, sep = " || "))
  for (i in seq_len(nrow(xref))) {
    x <- xref[i, ]
    ids <- paste0("USBF-PL-", cs_split(x$plant_ids))
    if (!all(ids %in% fac$facility_id)) stop("Crosswalk target not in the table: ", x$plant_ids)
    rows <- which(fac$facility_id %in% ids)
    if (x$source_file == "pcam_lfp_plants.csv") {
      r <- pu[pk == x$source_key, , drop = FALSE]
      txt <- sprintf("pcam_lfp_plants.csv [%s]: company '%s'; owner_hq '%s'; capacity_kt '%s' (%s); status '%s'; source %s",
                     x$source_key, r$company, r$owner_hq, r$capacity_kt, r$capacity_note, r$status_2026_12, r$source)
      if (grepl("recycled", paste(r$capacity_note, r$status_2026_12), ignore.case = TRUE)) fac$recycled_feed[rows] <- "yes"
    } else {
      r <- lu[lu$project_id == x$source_key, , drop = FALSE]
      txt <- sprintf("lithium_ownership_projects.csv [%s]: owners '%s'; operator '%s'; kt_product_2030 '%s'; status_2030 '%s'; source %s",
                     x$source_key, r$owners, r$operator, r$kt_product_2030, r$status_2030, r$source)
      fac$ultimate_owner[rows] <- r$owners
    }
    fac$also_in[rows] <- add_note(fac$also_in[rows], cs_bf_squish(txt))
  }
  fac
}

# Full table from the six inputs (data frames read as character). Rows ordered by stage then facility_id.
cs_bf_build <- function(pp, own, loc, nb, pcam, lith) {
  fac <- rbind(cs_bf_from_pipeline(pp, own, loc), cs_bf_from_naatbatt_components(nb))
  fac <- cs_bf_apply_xrefs(fac, pcam, lith)
  fac$site_group <- cs_bf_site_group(fac$operator, fac$city, fac$state)
  fac <- fac[order(fac$stage, fac$facility_id), CS_BF_COLUMNS]
  rownames(fac) <- NULL
  fac
}

# ---- validation --------------------------------------------------------------------------------------------------
# Same shape as cs_validate_table(): table, check, severity, detail (empty data frame when clean).
cs_bf_validate <- function(fac) {
  iss <- list()
  add <- function(check, severity, detail) iss[[length(iss) + 1]] <<- data.frame(
    table = "us_battery_chain_facilities", check = check, severity = severity, detail = detail, stringsAsFactors = FALSE)
  miss <- setdiff(CS_BF_COLUMNS, names(fac))
  if (length(miss)) { add("missing_columns", "error", paste(miss, collapse = ", ")); return(do.call(rbind, iss)) }
  if (any(is.na(fac$facility_id) | !grepl("^USBF-(PL|NB)-[A-Za-z0-9]+$", fac$facility_id)))
    add("facility_id_format", "error", paste(utils::head(fac$facility_id[!grepl("^USBF-(PL|NB)-", fac$facility_id)], 5), collapse = ", "))
  dup <- unique(fac$facility_id[duplicated(fac$facility_id)])
  if (length(dup)) add("duplicate_facility_id", "error", paste(dup, collapse = ", "))
  dsrc <- paste(fac$source_file, fac$source_row_id)
  if (any(duplicated(dsrc))) add("duplicate_source_row", "error", paste(unique(dsrc[duplicated(dsrc)]), collapse = ", "))
  bad <- setdiff(unique(fac$stage), CS_BF_STAGES$stage_id)
  if (length(bad) || any(is.na(fac$stage))) add("stage_vocab", "error", paste(c(bad, if (any(is.na(fac$stage))) "NA"), collapse = ", "))
  cov_bad <- vapply(seq_len(nrow(fac)), function(i) {
    s <- cs_split(fac$stages_covered[i]); !length(s) || !all(s %in% CS_BF_STAGES$stage_id) || !fac$stage[i] %in% s
  }, logical(1))
  if (any(cov_bad)) add("stages_covered", "error", paste(fac$facility_id[cov_bad], collapse = ", "))
  bad <- setdiff(unique(fac$status), CS_BF_STATUS)
  if (length(bad) || any(is.na(fac$status))) add("status_vocab", "error", paste(c(bad, if (any(is.na(fac$status))) "NA"), collapse = ", "))
  v <- fac$capacity_value[!is.na(fac$capacity_value)]
  if (any(is.na(suppressWarnings(as.numeric(v))))) add("capacity_numeric", "error", paste(utils::head(v[is.na(suppressWarnings(as.numeric(v)))], 5), collapse = ", "))
  nounit <- !is.na(fac$capacity_value) & is.na(fac$capacity_unit)
  if (any(nounit)) add("capacity_without_unit", "warning", paste(fac$facility_id[nounit], collapse = ", "))
  hq <- unlist(lapply(fac$owner_hq_iso3, cs_split))
  bad <- unique(hq[!grepl("^[A-Z]{3}$", hq)])
  if (length(bad)) add("owner_hq_iso3_format", "error", paste(bad, collapse = ", "))
  nohq <- is.na(fac$owner_hq_iso3)
  if (any(nohq)) add("owner_hq_not_stated", "warning", paste(fac$facility_id[nohq], collapse = ", "))
  yr <- fac$online_year[!is.na(fac$online_year)]
  if (any(!grepl("^(19|20)[0-9]{2}$", yr))) add("online_year_format", "error", paste(unique(yr[!grepl("^(19|20)[0-9]{2}$", yr)]), collapse = ", "))
  la <- suppressWarnings(as.numeric(fac$lat)); lo <- suppressWarnings(as.numeric(fac$lon))
  if (any(!is.na(la) & (la < 18 | la > 72)) || any(!is.na(lo) & (lo < -180 | lo > -60)))
    add("coordinates_outside_us", "error", paste(fac$facility_id[(!is.na(la) & (la < 18 | la > 72)) | (!is.na(lo) & (lo < -180 | lo > -60))], collapse = ", "))
  if (any(is.na(fac$source_file) | is.na(fac$source_row_id))) add("source_reference", "error", "missing source_file or source_row_id")
  nocell <- fac$stage == "BSC-S4" & is.na(fac$cell_plant_id)
  if (any(nocell)) add("cell_without_ownership_row", "warning", paste(fac$facility_id[nocell], collapse = ", "))
  if (length(iss)) do.call(rbind, iss) else
    data.frame(table = character(), check = character(), severity = character(), detail = character())
}

# ---- summaries (counts only; capacities are never summed across units) -------------------------------------------
# Records and distinct site groups by any columns of the table (default stage x status).
cs_bf_summarise <- function(fac, by = c("stage", "status")) {
  fac <- as.data.frame(fac, stringsAsFactors = FALSE)
  key <- do.call(paste, c(lapply(by, function(b) ifelse(is.na(fac[[b]]), "(not stated)", fac[[b]])), sep = "\r"))
  parts <- split(seq_len(nrow(fac)), key)
  out <- do.call(rbind, lapply(names(parts), function(k) {
    i <- parts[[k]]
    d <- as.data.frame(as.list(stats::setNames(strsplit(k, "\r", fixed = TRUE)[[1]], by)), stringsAsFactors = FALSE)
    d$n_records <- length(i)
    d$n_site_groups <- length(unique(fac$site_group[i]))
    d$n_with_capacity <- sum(!is.na(fac$capacity_value[i]))
    d$n_gcim_linked <- sum(fac$capacity_gcim_flag[i] != "none")
    d
  }))
  out <- out[do.call(order, out[by]), , drop = FALSE]
  rownames(out) <- NULL
  out
}

# Stage x status matrix of record counts (every stage and status shown, zeros included).
cs_bf_stage_status_matrix <- function(fac) {
  t <- table(factor(fac$stage, levels = CS_BF_STAGES$stage_id), factor(fac$status, levels = CS_BF_STATUS))
  m <- as.data.frame.matrix(t)
  data.frame(stage = rownames(m), stage_name = CS_BF_STAGES$stage_name[match(rownames(m), CS_BF_STAGES$stage_id)],
             m, total = rowSums(m), row.names = NULL, check.names = FALSE, stringsAsFactors = FALSE)
}

# Records by owner HQ country (optionally within `by`). A record with several owner HQs (JVs) is counted once under
# each, so n_records is not additive across countries; n_sole counts records whose only owner HQ is that country.
cs_bf_by_owner_hq <- function(fac, by = "stage") {
  fac <- as.data.frame(fac, stringsAsFactors = FALSE)
  long <- do.call(rbind, lapply(seq_len(nrow(fac)), function(i) {
    hq <- cs_split(fac$owner_hq_iso3[i]); if (!length(hq)) hq <- "(not stated)"
    d <- data.frame(owner_hq_iso3 = hq, joint = length(hq) > 1, stringsAsFactors = FALSE)
    for (b in by) d[[b]] <- fac[[b]][i]
    d
  }))
  cols <- c(by, "owner_hq_iso3")
  key <- do.call(paste, c(long[cols], sep = "\r"))
  parts <- split(seq_len(nrow(long)), key)
  out <- do.call(rbind, lapply(names(parts), function(k) {
    i <- parts[[k]]
    d <- as.data.frame(as.list(stats::setNames(strsplit(k, "\r", fixed = TRUE)[[1]], cols)), stringsAsFactors = FALSE)
    d$n_records <- length(i); d$n_sole <- sum(!long$joint[i]); d$n_joint <- sum(long$joint[i])
    d
  }))
  out <- out[do.call(order, c(out[by], list(-out$n_records), list(out$owner_hq_iso3))), , drop = FALSE]
  rownames(out) <- NULL
  out
}
