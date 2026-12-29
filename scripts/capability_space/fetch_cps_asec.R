# Industrial Capability Space: acquire CPS Annual Social and Economic Supplement (ASEC) person records for worker
# moves between industries (Output L3, test A3 of docs/capability_space/AUTO_SPILLOVER_TEST_PLAN.md).
# Source: api.census.gov/data/<year>/cps/asec/mar, employed persons with a job last year (filtered by the API).
#
# Usage (from the repo root):  Rscript scripts/capability_space/fetch_cps_asec.R
# Env (optional): CS_ASEC_YEARS="2003,2004"; OPSI_CS_VINTAGE=YYYY-MM-DD to reuse an earlier raw vintage.
# Needs CENSUS_API_KEY. One request per survey year (cached), plus that year's variables.json, against which every
# variable name is checked. Microdata stay in git-ignored folders; only aggregates leave them.
#
# Outputs: outputs/capability_space/normalized/census_cps_asec/asec_moves_persons.csv.gz (git-ignored microdata:
#            last-year industry in manufacturing), asec_moves_qa.csv.gz, asec_codes_seen.csv.gz

local({
  fa <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  here <- if (length(fa)) dirname(normalizePath(sub("^--file=", "", fa[1]))) else getwd()
  f <- file.path(here, "..", "utils", "capability_space_io.R")
  if (!file.exists(f)) f <- file.path(getwd(), "scripts", "utils", "capability_space_io.R")
  source(f)
})
cfg <- cs_config(cs_find_root())
source(file.path(cfg$root, "R", "capability_space", "cs_worker_moves.R"))

SOURCE_ID <- "census_cps_asec"
ys <- Sys.getenv("CS_ASEC_YEARS", "")
YEARS <- if (nzchar(ys)) as.integer(strsplit(ys, ",")[[1]]) else setdiff(1992:2026, 1994)
# 1994 is dropped: the API file for that year has labor force status (A_LFSR) = 0 for every record, so people with
# a job now cannot be identified (checked 2026-12-28).
key <- cs_key(cfg, "census")
vintage <- cs_vintage()
base <- function(y) sprintf("https://api.census.gov/data/%d/cps/asec/mar", y)

# Standard name -> candidate API names (first one present in the year's variables.json is used) and a pattern
# the official label must match. Optional fields may be absent (NA).
WANT <- list(
  hh = list(c("H_SEQ", "PH_SEQ"), "household|sequence"), age = list("A_AGE", "age"), sex = list("A_SEX", "sex"),
  hga = list("A_HGA", "educational attainment"), weight = list("MARSUPWT", "weight, march supplement"),
  state = list(c("GESTFIPS", "STATE"), "fips state|state code", optional = TRUE),
  ind_last = list("INDUSTRY", "longest job"), ind_now = list(c("PEIOIND", "A_IND"), "main job|industry|current"),
  occ_last = list("OCCUP", "longest job"), occ_now = list(c("PEIOOCC", "A_OCC"), "main job|occupation|current"),
  occ_major_last = list("WEMOCG", "occupation"), dtind_now = list("A_DTIND", "industry"),
  cow_last = list("LJCW", "class of worker"), cow_now = list("A_CLSWKR", "class of worker"),
  fl_665 = list("FL_665", "665"), flag_ind_last = list("I_INDUS", "allocation flag for indus"),
  flag_ind_now = list("AXIND", "allocation flag for a_ind", optional = TRUE),
  flag_cow_now = list("AXCLSWKR", "allocation flag for a_clswkr"))

persons <- list(); qa <- list(); seen <- list()
for (y in YEARS) {
  vp <- cs_download(cfg, SOURCE_ID, paste0(base(y), "/variables.json"), sprintf("variables_%d.json", y), vintage)
  if (is.na(vp)) stop("No variables.json for ", y)
  meta <- jsonlite::fromJSON(vp, simplifyVector = FALSE)$variables
  vars <- vapply(names(WANT), function(nm) {
    w <- WANT[[nm]]; hit <- w[[1]][w[[1]] %in% names(meta)]
    if (!length(hit)) { if (isTRUE(w$optional)) return(NA_character_) else stop(y, ": no variable for ", nm) }
    if (!grepl(w[[2]], meta[[hit[1]]]$label, ignore.case = TRUE)) stop(y, ": unexpected label for ", hit[1], ": ", meta[[hit[1]]]$label)
    hit[1]
  }, character(1))
  url <- sprintf("%s?get=%s&A_LFSR=1&A_LFSR=2&WORKYN=1&key=%s", base(y), paste(unique(stats::na.omit(vars)), collapse = ","), key)
  p <- cs_download(cfg, SOURCE_ID, url, sprintf("asec_%d_employed.json", y), vintage)
  if (is.na(p)) stop("No ASEC records for ", y)
  d <- cs_wm_tidy(cs_wm_api_frame(jsonlite::fromJSON(p)), y, as.list(vars))
  known <- as.integer(names(meta$INDUSTRY$values$item))
  mc <- d$ind_last[d$origin_mfg %in% TRUE]
  cs <- as.data.frame(table(code = mc), stringsAsFactors = FALSE)
  seen[[as.character(y)]] <- data.frame(year = y, scheme = cs_wm_scheme(y), code = as.integer(cs$code), records = cs$Freq,
                                        group = cs_wm_group(cs$code, y), in_code_list = as.integer(cs$code) %in% known)
  ad <- d$age >= 18
  qa[[as.character(y)]] <- data.frame(
    year = y, scheme = cs_wm_scheme(y), records = nrow(d), adults = sum(ad), adults_weighted = sum(d$weight[ad]),
    ind_last_missing = sum(is.na(d$origin[ad])), ind_now_missing = sum(is.na(d$dest[ad])),
    supplement_imputed = sum(d$alloc_supplement[ad]), ind_last_allocated = sum(d$alloc_ind_last[ad] & !d$alloc_supplement[ad]),
    cow_now_allocated = sum(!(d$flag_cow_now[ad] %in% 0)),
    ind_now_flag_in_file = !is.na(vars[["flag_ind_now"]]),
    ind_now_allocated = if (is.na(vars[["flag_ind_now"]])) NA else sum(!(d$flag_ind_now[ad] %in% 0)),
    both_now_flags = if (is.na(vars[["flag_ind_now"]])) NA else sum(!(d$flag_ind_now[ad] %in% 0) & !(d$flag_cow_now[ad] %in% 0)),
    state_in_file = !is.na(vars[["state"]]))
  # industry subsector of last year's code, from the file's own recode of the current job (A_DTIND)
  k <- d[d$ind_now > 0 & d$dtind_now > 0 & !is.na(d$dtind_now), c("ind_now", "dtind_now")]
  m <- tapply(k$dtind_now, k$ind_now, function(z) as.numeric(names(which.max(table(z)))))
  d$dtind_last <- unname(m[as.character(d$ind_last)])
  persons[[as.character(y)]] <- d[d$origin_mfg %in% TRUE & ad, ]
  cs_log(cfg, SOURCE_ID, sprintf("%d: %d employed persons with a job last year, %d adults from manufacturing", y, nrow(d),
                                 nrow(persons[[as.character(y)]])))
}
persons <- do.call(rbind, persons); qa <- do.call(rbind, qa); seen <- do.call(rbind, seen)
cs_write_normalized(cfg, persons, SOURCE_ID, "asec_moves_persons")
cs_write_normalized(cfg, qa, SOURCE_ID, "asec_moves_qa")
cs_write_normalized(cfg, seen, SOURCE_ID, "asec_codes_seen")
if (any(!seen$in_code_list)) print(seen[!seen$in_code_list, ])
print(qa, row.names = FALSE)
