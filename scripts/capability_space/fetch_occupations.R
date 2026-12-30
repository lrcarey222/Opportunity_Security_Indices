# Industrial Capability Space: occupations workstream acquisition.
#   (1) O*NET database (text release zip): normalised long tables for all occupations, the O*NET-SOC ->
#       SOC 2018 concordance, and importance/level observations for knowledge, skills, abilities and
#       work activities (+ job zones).
#   (2) BLS OEWS national industry-specific estimates (latest survey year) via the BLS Public Data API v2.
# Run from the repo root:  Rscript scripts/capability_space/fetch_occupations.R
# Options (env): OPSI_ONET_RELEASE (default 31_1), OPSI_OEWS_MAX_CALLS (default 116 new API calls),
#                OPSI_OEWS_DRY_RUN=1 (print the request plan, no OEWS calls), OPSI_SKIP_ONET=1,
#                OPSI_CS_BASE_VINTAGE (read cached OEWS batches from this raw vintage first; requests not
#                cached there are made and written to the run vintage OPSI_CS_VINTAGE).

source(file.path(local({
  fa <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  if (length(fa)) dirname(dirname(normalizePath(sub("^--file=", "", fa[1]), winslash = "/"))) else "scripts"
}), "utils", "capability_space_io.R"))
root <- cs_find_root()
cs_source_engine(root)
cfg <- cs_config(root)
vintage <- cs_vintage()
extraction_date <- format(Sys.Date(), "%Y-%m-%d")

# ======================================================================================================
# (1) O*NET
# ======================================================================================================
# OPSI_SKIP_ONET=1 reuses the concordance written by an earlier run (O*NET normalisation takes ~15 min).
skip_onet <- Sys.getenv("OPSI_SKIP_ONET", "") == "1" && file.exists(cs_path(cfg, "concordances", "onet_soc2018.csv"))
if (skip_onet) {
  conc <- readr::read_csv(cs_path(cfg, "concordances", "onet_soc2018.csv"), col_types = readr::cols(.default = "c"))
  conc$is_soc_base <- conc$is_soc_base == "TRUE"
} else {
  release_tag <- Sys.getenv("OPSI_ONET_RELEASE", "31_1")
  release <- paste0("O*NET ", sub("_", ".", release_tag), " Database")
  zip_name <- sprintf("db_%s_text.zip", release_tag)
  zip_path <- cs_download(cfg, "onet_db", sprintf("https://www.onetcenter.org/dl_files/database/%s", zip_name), zip_name)
  if (is.na(zip_path)) stop("O*NET download failed: ", zip_name)

  exdir <- file.path(tempdir(), "onet_text")
  unlink(exdir, recursive = TRUE)
  utils::unzip(zip_path, exdir = exdir)
  onet_dir <- list.dirs(exdir, recursive = FALSE)[1]
  read_onet <- function(name) {
    f <- file.path(onet_dir, paste0(name, ".txt"))
    if (!file.exists(f)) { cs_log(cfg, "onet_db", paste("file not in release:", name)); return(NULL) }
    readr::read_tsv(f, col_types = readr::cols(.default = readr::col_character()), quote = "",
                    na = character(), progress = FALSE, locale = readr::locale(encoding = "UTF-8"))
  }
  readme <- read_onet("Read Me")
  if (!is.null(readme)) release <- paste(names(readme)[1], "-", readme[[1]][1])

  # Rating files (long layout). O*NET 30.x 'Skills' was split in 31.x into Essential (2.A) and
  # Transferable (2.B) skills; both are kept under their own domain names.
  rating_files <- c(knowledge = "Knowledge", essential_skills = "Essential Skills",
                    transferable_skills = "Transferable Skills", skills = "Skills", abilities = "Abilities",
                    work_activities = "Work Activities", work_styles = "Work Styles", work_context = "Work Context",
                    education = "Education", training_experience = "Training and Experience",
                    task_ratings = "Task Ratings")
  ratings <- list()
  for (dom in names(rating_files)) {
    raw <- read_onet(rating_files[[dom]])
    if (is.null(raw)) next
    ratings[[dom]] <- cs_occupations_normalize_ratings(raw, dom)
    cs_write_normalized(cfg, ratings[[dom]], "onet_db", dom)
  }

  # Reference / non-rating tables, renamed to snake_case and written as-is.
  ref_files <- c(occupation_data = "Occupation Data", content_model_reference = "Content Model Reference",
                 scales_reference = "Scales Reference", job_zones = "Job Zones", job_zone_reference = "Job Zone Reference",
                 task_statements = "Task Statements", task_categories = "Task Categories",
                 software_skills = "Software Skills", technology_skills = "Technology Skills", tools_used = "Tools Used",
                 education_categories = "Education Categories",
                 training_experience_categories = "Training and Experience Categories",
                 work_context_categories = "Work Context Categories", level_scale_anchors = "Level Scale Anchors",
                 tasks_to_dwas = "Tasks to DWAs", gwas_to_iwas_to_dwas = "GWAs to IWAs to DWAs",
                 related_occupations = "Related Occupations", occupation_level_metadata = "Occupation Level Metadata")
  refs <- list()
  for (nm in names(ref_files)) {
    raw <- read_onet(ref_files[[nm]])
    if (is.null(raw)) next
    refs[[nm]] <- cs_occupations_rename(as.data.frame(raw, check.names = FALSE))
    cs_write_normalized(cfg, refs[[nm]], "onet_db", nm)
  }
  unlink(exdir, recursive = TRUE)

  # Concordance O*NET-SOC 2019 -> SOC 2018
  conc <- cs_occupations_onet_soc_concordance(refs$occupation_data)
  conc$source_id <- "onet_db"
  conc$method <- "O*NET-SOC 2019 code with the two-digit O*NET suffix dropped; '.00' equals the SOC 2018 detailed code"
  dir.create(cs_path(cfg, "concordances"), recursive = TRUE, showWarnings = FALSE)
  readr::write_csv(conc, cs_path(cfg, "concordances", "onet_soc2018.csv"), na = "")

  # Observations: importance + level for knowledge, skills, abilities, work activities; job zones.
  obs_domains <- intersect(c("knowledge", "essential_skills", "transferable_skills", "skills", "abilities", "work_activities"),
                           names(ratings))
  onet_obs <- do.call(rbind, lapply(obs_domains, function(d)
    cs_occupations_onet_observations(ratings[[d]], release, vintage, extraction_date)))
  onet_obs <- rbind(onet_obs, cs_occupations_job_zone_observations(refs$job_zones, release, vintage, extraction_date))
  cs_write_observations(cfg, onet_obs, "onet_db")
  cs_log(cfg, "onet_db", sprintf("%s: %d occupations, %d rating domains, %d observations",
                                  release, nrow(refs$occupation_data), length(ratings), nrow(onet_obs)))
}

# ======================================================================================================
# (2) BLS OEWS national industry-specific estimates (API v2; latest survey year only)
# ======================================================================================================
# OEWS industry cells for the module industries (discovered 2026-12-15 against the API: OEWS publishes
# 3- and 4-digit NAICS plus OEWS-specific aggregates such as 3330A1; no 5/6-digit cells in this range).
oews_ind <- data.frame(
  oews_industry = c("336100", "336200", "336300",
                    "336400", "335300", "334400", "333500", "3330A1", "334500", "335900",
                    "333600", "334100", "336500", "336600", "336900", "331100", "331500", "3320A1", "3320A2",
                    "332700", "326100", "326200", "325000", "336000", "335000", "334000", "333000", "332000",
                    "331000", "326000", "000000"),
  naics = c("3361", "3362", "3363",
            "3364", "3353", "3344", "3335", "3331+3332+3334+3339", "3345", "3359",
            "3336", "3341", "3365", "3366", "3369", "3311", "3315", "3321+3322+3325+3326+3329", "3323+3324",
            "3327", "3261", "3262", "325", "336", "335", "334", "333", "332", "331", "326", "all"),
  label = c("Motor vehicle manufacturing", "Motor vehicle body and trailer manufacturing", "Motor vehicle parts manufacturing",
            "Aerospace product and parts", "Electrical equipment manufacturing", "Semiconductor and other electronic components",
            "Metalworking machinery", "OEWS aggregate: agricultural/construction/mining, industrial, commercial and service, other general purpose machinery",
            "Navigational, measuring, electromedical and control instruments", "Other electrical equipment and components (incl. storage batteries)",
            "Engine, turbine and power transmission equipment", "Computer and peripheral equipment", "Railroad rolling stock",
            "Ship and boat building", "Other transportation equipment", "Iron and steel mills and ferroalloy", "Foundries",
            "OEWS aggregate: forging and stamping, cutlery and handtools, hardware, spring and wire, other fabricated metal",
            "OEWS aggregate: architectural and structural metals; boiler, tank and shipping container",
            "Machine shops; turned products; screws, nuts and bolts", "Plastics product manufacturing", "Rubber product manufacturing",
            "Chemical manufacturing", "Transportation equipment manufacturing", "Electrical equipment, appliance and component manufacturing",
            "Computer and electronic product manufacturing", "Machinery manufacturing", "Fabricated metal product manufacturing",
            "Primary metal manufacturing", "Plastics and rubber products manufacturing", "Cross-industry (all industries)"),
  tier = c(rep("focal", 3), rep("priority", 6), "major", rep("major", 21)),
  stringsAsFactors = FALSE
)
cs_write_normalized(cfg, oews_ind, "bls_oews", "oews_industries")

# Occupation lists from the SOC 2018 detailed codes in O*NET (the '.00' codes).
soc_base <- conc[conc$is_soc_base, c("soc2018_code", "onetsoc_title")]
soc_titles <- stats::setNames(soc_base$onetsoc_title, soc_base$soc2018_code)
major_groups <- c("00-0000", sprintf("%02d-0000", c(11, 13, 15, 17, 19, 21, 23, 25, 27, 29, 31, 33, 35, 37, 39, 41,
                                                     43, 45, 47, 49, 51, 53)))
soc_titles[["00-0000"]] <- "All occupations"
# SOC 2018 codes O*NET does not carry as '.00' bases (O*NET keeps 51-2022/51-2023 where SOC 2018 and OEWS
# publish only 51-2028), so they were never requested before 2026-12-21. Requested in phase C below.
soc_supp <- cs_occupations_soc2018_supplement()
soc_titles[soc_supp$soc] <- soc_supp$title
mg <- substr(soc_base$soc2018_code, 1, 2)
extra_53 <- c("53-1042", "53-1043", "53-3032", "53-3033", "53-7011", "53-7021", "53-7051", "53-7062", "53-7063",
              "53-7064", "53-7065", "53-7199")
extra_43_47 <- c("43-1011", "43-5061", "43-5071", "47-1011", "47-2061", "47-2111", "47-2152", "47-2211")
detail_focal <- sort(unique(c(soc_base$soc2018_code[mg %in% c("11", "13", "15", "17", "19", "49", "51")],
                              extra_53, extra_43_47)))
detail_focal <- intersect(detail_focal, soc_base$soc2018_code)
# OEWS publishes some SOC broad-group aggregates where it cannot split detailed occupations (e.g. 51-2090);
# for the focal industries request the broad code of every broad group with 2+ detailed codes.
broad <- paste0(substr(detail_focal, 1, 6), "0")
broad_n <- table(broad)
broad_focal <- setdiff(names(broad_n)[broad_n >= 2], detail_focal)
broad_focal <- broad_focal[substr(broad_focal, 1, 2) %in% c("17", "49", "51")]
# Priority comparators: engineering, maintenance and production occupations in full, plus a short list of
# management, business and computer occupations that staff manufacturing plants (API call budget).
prio_named <- c("11-1021", "11-3051", "11-3071", "11-9041", "11-9121", "13-1023", "13-1081", "13-1082",
                "15-1211", "15-1252", "15-1253", "15-2031", "15-2041")
prio_49 <- c("49-1011", "49-2094", "49-9012", "49-9041", "49-9043", "49-9044", "49-9051", "49-9062", "49-9071")
detail_priority <- sort(unique(c(detail_focal[substr(detail_focal, 1, 2) %in% c("17", "51")], intersect(prio_49, detail_focal),
                                 extra_53, extra_43_47, intersect(prio_named, detail_focal))))

oews_url <- "https://api.bls.gov/publicAPI/v2/timeseries/data/"
max_calls <- as.integer(Sys.getenv("OPSI_OEWS_MAX_CALLS", "116"))
dry_run <- Sys.getenv("OPSI_OEWS_DRY_RUN", "") == "1"
calls_made <- 0L
bls_key <- if (dry_run) "" else cs_key(cfg, "bls")
base_vintage <- Sys.getenv("OPSI_CS_BASE_VINTAGE", vintage)
# Raw vintage holding a cached file: the base vintage if the file is there, else the run vintage (new requests).
oews_vintage <- function(fname) {
  if (file.exists(file.path(cs_path(cfg, "raw", "bls_oews", base_vintage), fname))) base_vintage else vintage
}

# Fetch a set of series ids in batches of 50; cached per batch (file name = hash of the batch).
fetch_series <- function(ids, tag) {
  out <- list()
  for (b in cs_occupations_batches(sort(unique(ids)), 50)) {
    fname <- sprintf("oews_%s_%s.json", tag, substr(digest::digest(paste(b, collapse = ","), algo = "sha1"), 1, 12))
    vin <- oews_vintage(fname)
    dest <- file.path(cs_raw_dir(cfg, "bls_oews", vin), fname)
    if (!file.exists(dest)) {
      if (calls_made >= max_calls) { cs_log(cfg, "bls_oews", paste("call budget reached; skipped batch", fname)); next }
      calls_made <<- calls_made + 1L
    }
    p <- cs_download(cfg, "bls_oews", oews_url, fname, vintage = vin, headers = c("Content-Type" = "application/json"),
                     body = cs_occupations_bls_body(b, bls_key))
    if (is.na(p)) next
    r <- jsonlite::fromJSON(p, simplifyVector = FALSE)
    if (!identical(r$status, "REQUEST_SUCCEEDED")) {
      cs_log(cfg, "bls_oews", paste("API status", r$status, "for", fname, "-", paste(utils::head(unlist(r$message), 2), collapse = " ")))
      if (grepl("threshold|limit", paste(unlist(r$message), collapse = " "), ignore.case = TRUE)) unlink(p)
      next
    }
    out[[length(out) + 1]] <- cs_occupations_parse_bls(r)
  }
  if (length(out)) do.call(rbind, out) else cs_occupations_parse_bls(list())
}

sid <- function(ind, socs, dt) as.vector(outer(socs, ind, function(s, i) cs_occupations_oews_series_id(i, s, dt)))
focal <- oews_ind$oews_industry[oews_ind$tier == "focal"]
prio <- oews_ind$oews_industry[oews_ind$tier == "priority"]
majr <- oews_ind$oews_industry[oews_ind$tier == "major"]
# Wages for major groups only in 4-digit / OEWS-aggregate industries and cross-industry (not 3-digit totals).
majr4 <- majr[!grepl("^[0-9]{3}000$", majr)]

# Phase A: employment for every requested cell (discovers which cells OEWS publishes).
ids_a <- c(sid(focal, c(major_groups, detail_focal, broad_focal), "01"),
           sid(prio, c(major_groups, detail_priority), "01"),
           sid(majr, major_groups, "01"), sid(majr4, major_groups, "04"))
message(sprintf("OEWS plan: phase A %d series (%d calls); focal detail %d + broad %d, priority detail %d",
                length(ids_a), ceiling(length(ids_a) / 50), length(detail_focal), length(broad_focal), length(detail_priority)))
if (dry_run) quit(save = "no")
pa <- fetch_series(ids_a, "a")
have <- cs_occupations_parse_series_id(pa$series_id[!is.na(pa$value_raw)])
have <- unique(have[have$datatype == "01", c("oews_industry", "soc6")])

# Phase B: mean wage (+ median for focal) for published cells in focal + priority industries.
hf <- have[have$oews_industry %in% focal, ]
hp <- have[have$oews_industry %in% prio, ]
# Ordered by priority: if the call budget runs out, focal medians are the first to go.
ids_b1 <- cs_occupations_oews_series_id(hf$oews_industry, hf$soc6, "04")
ids_b2 <- cs_occupations_oews_series_id(hp$oews_industry, hp$soc6, "04")
ids_b3 <- cs_occupations_oews_series_id(hf$oews_industry, hf$soc6, "13")
message(sprintf("OEWS phase B: %d + %d + %d series; calls used so far %d", length(ids_b1), length(ids_b2),
                length(ids_b3), calls_made))
pb <- rbind(fetch_series(ids_b1, "b"), fetch_series(ids_b2, "b"), fetch_series(ids_b3, "b"))

# Phase C (grid pilot, 2026-12-21): kept separate from A/B so the cached A/B batches keep their composition.
#   C1 employment: SOC 2018 codes missing from the O*NET-based lists (51-2028) in focal, priority and 335900;
#      the assembler broad groups 51-2020 / 51-2090 in priority industries and 335900; detailed and broad
#      SOC 17 / 51 occupations in 335900 (other electrical equipment and components: wire, wiring devices,
#      misc. electrical equipment).
#   C2 wages: mean + median for every cell C1 found published; median for the published 335300 cells.
grid_ind <- "335900"
d1751 <- detail_priority[substr(detail_priority, 1, 2) %in% c("17", "51")]
b1751 <- broad_focal[substr(broad_focal, 1, 2) %in% c("17", "51")]
ids_c1 <- c(sid(c(focal, prio, grid_ind), soc_supp$soc[soc_supp$level == "detailed"], "01"),
            sid(c(prio, grid_ind), soc_supp$soc[soc_supp$level == "broad"], "01"),
            sid(grid_ind, c(d1751, b1751), "01"))
ids_c1 <- setdiff(unique(ids_c1), ids_a)
pc1 <- fetch_series(ids_c1, "c")
hc <- cs_occupations_parse_series_id(pc1$series_id[!is.na(pc1$value_raw)])
hc <- unique(hc[hc$datatype == "01", c("oews_industry", "soc6")])
h33 <- have[have$oews_industry == "335300", ]
ids_c2 <- c(cs_occupations_oews_series_id(hc$oews_industry, hc$soc6, "04"),
            cs_occupations_oews_series_id(hc$oews_industry, hc$soc6, "13"),
            cs_occupations_oews_series_id(h33$oews_industry, h33$soc6, "13"))
ids_c2 <- setdiff(unique(ids_c2), c(ids_b1, ids_b2, ids_b3))
message(sprintf("OEWS phase C: %d employment series, %d published; %d wage series; calls used so far %d",
                length(ids_c1), nrow(hc), length(ids_c2), calls_made))
pc2 <- fetch_series(ids_c2, "c")
parsed <- unique(rbind(pa, pb, pc1, pc2))
cs_write_normalized(cfg, parsed, "bls_oews", "oews_api_values")

oews_obs <- cs_occupations_oews_observations(parsed, oews_ind, soc_titles, vintage, extraction_date)
oews_obs <- rbind(oews_obs, cs_occupations_oews_shares(oews_obs, vintage, extraction_date))
cs_write_observations(cfg, oews_obs, "bls_oews")
cs_log(cfg, "bls_oews", sprintf("%d new API calls this run; %d observations (%d reported)", calls_made,
                                 nrow(oews_obs), sum(oews_obs$status == "reported")))
