# Industrial Capability Space: acquire BEA input-output accounts and BEA activities of multinational enterprises.
#   bea_io_summary     Summary-level (71 industries / 73 commodities) I-O accounts: Make, Use (before and after
#                      redefinitions), direct requirements (1997-2023, AllTablesIO.zip), total requirements
#                      IxC / CxC / IxI (1997-latest, BEA API InputOutput dataset), total domestic requirements
#                      and import matrices (1997-2023 xlsx), Supply-Use framework Use/Supply (API, 1997-latest).
#   bea_io_detail      Detail-level (~400 industries) benchmark-based tables for 2007, 2012, 2017: Make, Use,
#                      direct and total requirements, import matrix, Supply-Use (SUPPLY-USE.zip).
#   cs_derived_bea_io  Derived: share of each commodity's output sold to each technology's target industries
#                      (motor vehicles; grid equipment); Rasmussen backward / forward linkages; recomputed
#                      requirements for QA. Targets: io_targets in config/capability_space/technologies/*/networks.yml.
#   bea_amne_inward    BEA MNE API, inward: activities of majority-owned U.S. affiliates of foreign MNEs by
#                      industry and by country of ultimate beneficial owner (UBO), 2007-latest; FDI position.
# Usage (from the repo root): Rscript scripts/capability_space/fetch_bea_io_mne.R [--skip-mne]
#   --skip-mne  rebuild the I-O tables and derived indicators only (no MNE requests; bea_amne_inward untouched).
#   Rebuild from the raw cache: OPSI_CS_VINTAGE=<cached vintage>; OPSI_CS_EXTRACTION_DATE pins extraction_date.
# Key: BEA_KEY. BEA echoes the UserID inside every JSON response: each raw response is scrubbed of the key
# right after download (MANIFEST.csv status 'userid_redacted'). Raw responses are never printed.

suppressPackageStartupMessages({ library(dplyr) })
root <- local({
  fa <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  here <- if (length(fa)) dirname(normalizePath(sub("^--file=", "", fa[1]))) else getwd()
  d <- normalizePath(here, winslash = "/")
  while (!file.exists(file.path(d, "scripts", "utils", "capability_space_io.R")) && dirname(d) != d) d <- dirname(d)
  d
})
source(file.path(root, "scripts", "utils", "capability_space_io.R"))
cfg <- cs_config(cs_find_root(root))
cs_source_engine(cfg$root)
source(file.path(cfg$root, "R", "capability_space", "cs_bea_io_mne.R"))

args <- commandArgs(trailingOnly = TRUE)
skip_mne <- "--skip-mne" %in% args
vintage <- cs_vintage()
extraction_date <- Sys.getenv("OPSI_CS_EXTRACTION_DATE", format(Sys.Date(), "%Y-%m-%d"))
# With --skip-mne every request is normally served from the raw cache, so the key is optional there.
bea_key <- cs_key(cfg, "bea", required = !skip_mne)
BEA_API <- "https://apps.bea.gov/api/data"
XLS <- "https://apps.bea.gov/industry/xls/io-annual/"
SUM <- "bea_io_summary"; DET <- "bea_io_detail"; DRV <- "cs_derived_bea_io"; MNE <- "bea_amne_inward"
`%||%` <- function(a, b) if (is.null(a)) b else a
say <- function(...) { msg <- paste0(...); cat(msg, "\n"); cs_log(cfg, "bea_io_mne", msg) }
t0 <- Sys.time()

# --- downloads ----------------------------------------------------------------------------------------------

bea_get <- function(source_id, params, file) {
  url <- paste0(BEA_API, "?UserID=", bea_key, "&", params, "&ResultFormat=JSON")
  p <- cs_download(cfg, source_id, url, file, vintage = vintage)
  if (is.na(p)) return(NULL)
  txt <- readChar(p, file.size(p), useBytes = TRUE)
  if (nzchar(bea_key) && grepl(bea_key, txt, fixed = TRUE)) {
    writeChar(gsub(bea_key, "<redacted>", txt, fixed = TRUE), p, eos = NULL, useBytes = TRUE)
    cs_manifest_append(dirname(p), p, cs_redact(url), "userid_redacted")
  }
  j <- tryCatch(jsonlite::fromJSON(p), error = function(e) NULL)
  err <- if (is.null(j)) "unparseable JSON" else j$BEAAPI$Error %||% j$BEAAPI$Results$Error
  if (!is.null(err)) {
    msg <- if (is.character(err)) err else paste(unlist(err), collapse = " | ")
    cs_log(cfg, source_id, paste("BEA API error for", file, "-", substr(cs_redact(msg), 1, 200)))
    unlink(p)   # do not cache an error response
    return(NULL)
  }
  r <- j$BEAAPI$Results
  if (is.data.frame(r$Data)) r$Data else if (is.list(r$Data) && length(r$Data) && is.data.frame(r$Data[[1]])) r$Data[[1]] else
    if (is.data.frame(r) || (is.list(r) && length(r) && is.data.frame(r[[1]]$Data))) r[[1]]$Data else NULL
}
dl <- function(source_id, url, file) {
  p <- cs_download(cfg, source_id, url, file, vintage = vintage)
  if (is.na(p)) stop("download failed: ", file)
  p
}

sum_files <- c(alltables = "https://apps.bea.gov/industry/iTables%20Static%20Files/AllTablesIO.zip",
               sut = "https://apps.bea.gov/industry/release/zip/SUPPLY-USE.zip",
               dom_cxc = paste0(XLS, "CxC_Domestic_1997-2023_Summary.xlsx"),
               dom_ixc = paste0(XLS, "IxC_Domestic_1997-2023_Summary.xlsx"),
               dom_ixi = paste0(XLS, "IxI_Domestic_1997-2023_Summary.xlsx"),
               imp = paste0(XLS, "ImportMatrices_Before_Redefinitions_SUM_1997-2023.xlsx"))
sum_paths <- vapply(names(sum_files), function(k) {
  f <- if (k == "alltables") "AllTablesIO.zip" else if (k == "sut") "SUPPLY-USE.zip" else basename(sum_files[[k]])
  dl(SUM, sum_files[[k]], f) }, "")
det_files <- c(use_bef = "IOUse_Before_Redefinitions_PRO_2017_Detail.xlsx", make_bef = "IOMake_Before_Redefinitions_2017_Detail.xlsx",
               imp = "ImportMatrices_Before_Redefinitions_DET_2017.xlsx", tr_cxc = "CxC_TR_2017_PRO_DET.xlsx",
               tr_ixc = "IxC_TR_2017_PRO_DET.xlsx", tr_ixi = "IxI_TR_2017_PRO_DET.xlsx")
det_paths <- vapply(det_files, function(f) dl(DET, paste0(XLS, f), f), "")
names(det_paths) <- names(det_files)
api_io <- list()
for (tid in c(259, 262, 57, 59, 61)) {
  api_io[[as.character(tid)]] <- bea_get(SUM, paste0("method=GetData&DataSetName=InputOutput&TableID=", tid, "&Year=ALL"),
                                         paste0("api_InputOutput_", tid, ".json"))
  if (is.null(api_io[[as.character(tid)]])) stop("BEA InputOutput table ", tid, " unavailable")
}
say("downloads done (", round(as.numeric(difftime(Sys.time(), t0, units = "mins")), 1), " min)")

# Zipped workbooks are unpacked to a session temp dir (raw zips stay as downloaded).
unz_dir <- file.path(tempdir(), "bea_io"); dir.create(unz_dir, showWarnings = FALSE)
unzip(sum_paths[["alltables"]], exdir = unz_dir); unzip(sum_paths[["sut"]], exdir = unz_dir)
zf <- function(name) { f <- file.path(unz_dir, name); if (!file.exists(f)) stop("missing in zip: ", name); f }

# --- parse matrices ------------------------------------------------------------------------------------------

read_sheet <- function(path, sheet) suppressMessages(readxl::read_excel(path, sheet = sheet, col_names = FALSE, .name_repair = "minimal"))
codes_acc <- list()
parse_book <- function(path, table, level, years = NULL) {
  sh <- readxl::excel_sheets(path)
  sh <- sh[grepl("^(19|20)[0-9]{2}$", sh)]
  if (!is.null(years)) sh <- intersect(sh, as.character(years))
  out <- lapply(sh, function(s) {
    p <- cs_bea_io_mne_parse_matrix_sheet(read_sheet(path, s))
    codes_acc[[length(codes_acc) + 1]] <<- rbind(data.frame(p$rows, axis = "row"), data.frame(p$cols, axis = "col"))
    cbind(p$long, year = as.integer(s))
  })
  out <- do.call(rbind, out)
  out$level <- level; out$table <- table; out$file <- basename(path)
  out
}
api_long <- function(tid, table) {
  p <- cs_bea_io_mne_parse_api_io(api_io[[as.character(tid)]])
  codes_acc[[length(codes_acc) + 1]] <<- rbind(data.frame(code = p$row_code, label = p$row_label, axis = "row"),
                                               data.frame(code = p$col_code, label = p$col_label, axis = "col"))
  data.frame(row_code = p$row_code, col_code = p$col_code, value = p$value, flag = p$flag, year = p$year,
             level = "summary", table = table, file = paste0("api_InputOutput_", tid, ".json"), stringsAsFactors = FALSE)
}

mats <- list()
mats$s_use_bef  <- parse_book(zf("IOUse_Before_Redefinitions_PRO_1997-2023_Summary.xlsx"), "use_before_redefinitions_pro", "summary")
mats$s_use_aft  <- parse_book(zf("IOUse_After_Redefinitions_PRO_1997-2023_Summary.xlsx"), "use_after_redefinitions_pro", "summary")
mats$s_make_bef <- parse_book(zf("IOMake_Before_Redefinitions_PRO_1997-2023_Summary.xlsx"), "make_before_redefinitions", "summary")
mats$s_make_aft <- parse_book(zf("IOMake_After_Redefinitions_PRO_1997-2023_Summary.xlsx"), "make_after_redefinitions", "summary")
mats$s_dr       <- parse_book(zf("CxI_DR_1997-2023_Summary.xlsx"), "direct_requirements_cxi", "summary")
mats$s_tdr_cxc  <- parse_book(sum_paths[["dom_cxc"]], "total_domestic_requirements_cxc", "summary")
mats$s_tdr_ixc  <- parse_book(sum_paths[["dom_ixc"]], "total_domestic_requirements_ixc", "summary")
mats$s_tdr_ixi  <- parse_book(sum_paths[["dom_ixi"]], "total_domestic_requirements_ixi", "summary")
mats$s_imp      <- parse_book(sum_paths[["imp"]], "import_matrix_before_redefinitions", "summary")
mats$s_sut_use  <- api_long(259, "sut_use")
mats$s_sut_sup  <- api_long(262, "sut_supply")
mats$s_tr_ixc   <- api_long(57, "total_requirements_ixc")
mats$s_tr_cxc   <- api_long(59, "total_requirements_cxc")
mats$s_tr_ixi   <- api_long(61, "total_requirements_ixi")
say("summary matrices parsed")
mats$d_use_bef  <- parse_book(det_paths[["use_bef"]], "use_before_redefinitions_pro", "detail")
mats$d_use_aft  <- parse_book(zf("IOUse_After_Redefinitions_PRO_2017_Detail.xlsx"), "use_after_redefinitions_pro", "detail")
mats$d_make_bef <- parse_book(det_paths[["make_bef"]], "make_before_redefinitions", "detail")
mats$d_make_aft <- parse_book(zf("IOMake_After_Redefinitions_2017_Detail .xlsx"), "make_after_redefinitions", "detail")
mats$d_dr       <- parse_book(zf("CxI_DR_2017_Detail.xlsx"), "direct_requirements_cxi", "detail")
mats$d_tr_cxc   <- parse_book(det_paths[["tr_cxc"]], "total_requirements_cxc", "detail")
mats$d_tr_ixc   <- parse_book(det_paths[["tr_ixc"]], "total_requirements_ixc", "detail")
mats$d_tr_ixi   <- parse_book(det_paths[["tr_ixi"]], "total_requirements_ixi", "detail")
mats$d_imp      <- parse_book(det_paths[["imp"]], "import_matrix_before_redefinitions", "detail")
mats$d_sut_use  <- parse_book(zf("Use_SUT_Detail.xlsx"), "sut_use", "detail")
mats$d_sut_sup  <- parse_book(zf("Supply_Detail.xlsx"), "sut_supply", "detail")
say("detail matrices parsed")

for (k in names(mats)) {
  m <- mats[[k]]
  src <- if (m$level[1] == "summary") SUM else DET
  cs_write_normalized(cfg, m[, c("row_code", "col_code", "value", "flag", "year", "level", "table", "file")], src,
                      paste0("io_", m$level[1], "_", m$table[1]))
}
inv <- do.call(rbind, lapply(mats, function(m) data.frame(level = m$level[1], table = m$table[1], file = m$file[1],
  years = paste(range(m$year), collapse = "-"), n_years = length(unique(m$year)), cells = nrow(m),
  flagged = sum(!is.na(m$flag)), flags = paste(head(names(sort(table(m$flag), decreasing = TRUE)), 3), collapse = ";"))))
rownames(inv) <- NULL
cs_write_normalized(cfg, inv, SUM, "io_matrix_inventory")
print(inv[, c("level", "table", "years", "cells", "flagged", "flags")], row.names = FALSE)

# --- code list + NAICS concordance ------------------------------------------------------------------------

conc_raw <- cs_bea_io_mne_parse_naics_sheet(read_sheet(det_paths[["use_bef"]], "NAICS Codes"))
conc_det <- cs_bea_io_mne_expand_naics(conc_raw[conc_raw$level == "detail", ])
# Aggregate levels (sector / summary / u_summary): the union of their detail codes' NAICS codes, graded
# partial (an aggregate covers several NAICS codes) or ambiguous when no detail code has NAICS.
agg_rows <- conc_raw[conc_raw$level != "detail", setdiff(names(conc_raw), "naics_2017_text")]
conc_agg <- bind_rows(lapply(seq_len(nrow(agg_rows)), function(i) {
  a <- agg_rows[i, ]
  kids <- conc_det[(a$level == "sector" & conc_det$sector_code == a$bea_code) |
                   (a$level == "summary" & conc_det$summary_code %in% a$bea_code) |
                   (a$level == "u_summary" & conc_det$u_summary_code %in% a$bea_code), ]
  nc <- unique(na.omit(kids$naics_code))
  if (!length(nc)) nc <- NA_character_
  data.frame(a[rep(1, length(nc)), ], naics_code = nc, mapping_quality = ifelse(is.na(nc), "ambiguous", "partial"),
             stringsAsFactors = FALSE, row.names = NULL)
}))
conc <- bind_rows(conc_det, conc_agg)
all_codes <- do.call(rbind, codes_acc) %>% filter(!is.na(code)) %>% distinct(code, .keep_all = TRUE)
extra <- all_codes %>% filter(!code %in% conc$bea_code) %>%
  transmute(bea_code = code, label, level = "io_special", sector_code = NA_character_, summary_code = NA_character_,
            u_summary_code = NA_character_, note = "I-O table line without NAICS equivalent (total, value added, final use, special industry)",
            naics_code = NA_character_, mapping_quality = "ambiguous")
conc_out <- bind_rows(conc, extra) %>%
  mutate(naics_version = ifelse(is.na(naics_code), NA, "2017"), bea_io_vintage = "2024 comprehensive update (detail 2017 benchmark)",
         source_id = DET) %>%
  select(bea_code, label, level, sector_code, summary_code, u_summary_code, naics_code, naics_version, mapping_quality, note,
         bea_io_vintage, source_id)
conc_dir <- file.path(cfg$root, "data", "capability_space", "concordances"); dir.create(conc_dir, showWarnings = FALSE, recursive = TRUE)
readr::write_csv(conc_out, file.path(conc_dir, "bea_io_naics.csv"), na = "")
say("concordance: ", nrow(conc_out), " rows, ", length(unique(conc_out$bea_code)), " BEA codes; quality ",
    paste(names(table(conc_out$mapping_quality)), table(conc_out$mapping_quality), collapse = ", "))

# --- observations: industry totals ----------------------------------------------------------------------------

base <- list(geo_id = "USA", geo_level = "country", classification_system = "BEA_IO", period_type = "annual",
             vintage = vintage, extraction_date = extraction_date, quality_flag = "good")
mk <- function(df, src, ind, ver, unit, pb, ser, ev = "observed", note = NA_character_) {
  if (!nrow(df)) return(NULL)
  cs_make_observations(data.frame(indicator_id = ind, classification_code = df$code, classification_version = ver,
    period = as.character(df$year), value = df$value, unit = unit, price_basis = pb, source_id = src,
    source_series_id = ser, evidence_type = ev, quality_note = note, status = df$status %||% NA_character_,
    counterpart_geo_id = NA_character_, stringsAsFactors = FALSE), defaults = base)
}
VER_S_API <- "summary (71 industries), BEA I-O 2026 annual update vintage"
VER_S <- "summary (71 industries), BEA I-O 2024 comprehensive update vintage"
VER_D <- "detail (~400 industries), benchmark-based, BEA I-O 2024 comprehensive update vintage"
flag_status <- function(v, f) ifelse(!is.na(v), ifelse(v == 0, "zero", "reported"), ifelse(!is.na(f), "not_available", "missing"))

obs <- list(); obs[[SUM]] <- list(); obs[[DET]] <- list(); obs[[DRV]] <- list()
tot_rows_s <- c(gross_output = "T018", value_added = "VABAS", intermediate_inputs = "T005", compensation = "V001")
su <- mats$s_sut_use
for (m in names(tot_rows_s)) {
  d <- su %>% filter(row_code == tot_rows_s[[m]], cs_bea_io_mne_is_core_code(col_code)) %>%
    transmute(code = col_code, year, value, status = flag_status(value, flag))
  obs[[SUM]][[m]] <- mk(d, SUM, paste0("io_sum.", m), VER_S_API, "USD millions", "nominal",
                        paste0("InputOutput TableID 259 row ", tot_rows_s[[m]]))
}
tot_rows_d <- c(gross_output = "T008", value_added = "T006", intermediate_inputs = "T005", compensation = "V00100")
ud <- mats$d_use_bef
for (m in names(tot_rows_d)) {
  d <- ud %>% filter(row_code == tot_rows_d[[m]], cs_bea_io_mne_is_core_code(col_code)) %>%
    transmute(code = col_code, year, value, status = flag_status(value, flag))
  obs[[DET]][[m]] <- mk(d, DET, paste0("io_det.", m), VER_D, "USD millions", "nominal",
                        paste0("IOUse_Before_Redefinitions_PRO_Detail row ", tot_rows_d[[m]]))
}

# --- observations: linkage vectors of each technology's target industries ---------------------------------------

# Target industries per technology (auto first, so the auto observations keep their order).
io_specs <- Filter(Negate(is.null), lapply(names(cfg$technologies %||% list(auto = NULL)),
                                           function(t) cs_tech_spec(cfg, t, "networks")$io_targets))
if (!length(io_specs)) stop("no io_targets in config/capability_space/technologies/*/networks.yml")
S_TARGETS <- cs_bea_io_mne_io_targets(io_specs, "summary")
D_TARGETS <- cs_bea_io_mne_io_targets(io_specs, "detail")
SHARE_SPECS <- cs_bea_io_mne_share_specs(io_specs)
say("I-O targets: summary ", paste(S_TARGETS, collapse = ","), "; detail ", paste(D_TARGETS, collapse = ","),
    "; share-of-sales ", paste(vapply(SHARE_SPECS, function(x) x$indicator, ""), collapse = ","))
col_vec <- function(m, target, src, ind, ver, ser) {
  d <- m %>% filter(col_code == target, cs_bea_io_mne_is_core_code(row_code)) %>%
    transmute(code = row_code, year, value, status = flag_status(value, flag))
  mk(d, src, ind, ver, "USD per USD", "ratio", ser,
     note = paste0("Coefficient of row commodity/industry ", "for target ", target))
}
for (t in S_TARGETS) {
  tl <- tolower(t)
  obs[[SUM]][[paste0("dr_", t)]]  <- col_vec(mats$s_dr, t, SUM, paste0("io_sum.direct_req_cxi_", tl), VER_S, paste0("CxI_DR_1997-2023_Summary col ", t))
  obs[[SUM]][[paste0("trc_", t)]] <- col_vec(mats$s_tr_cxc, t, SUM, paste0("io_sum.total_req_cxc_", tl), VER_S_API, paste0("InputOutput TableID 59 col ", t))
  obs[[SUM]][[paste0("tri_", t)]] <- col_vec(mats$s_tr_ixi, t, SUM, paste0("io_sum.total_req_ixi_", tl), VER_S_API, paste0("InputOutput TableID 61 col ", t))
  obs[[SUM]][[paste0("tdr_", t)]] <- col_vec(mats$s_tdr_cxc, t, SUM, paste0("io_sum.total_dom_req_cxc_", tl), VER_S, paste0("CxC_Domestic_1997-2023_Summary col ", t))
}
for (t in D_TARGETS) {
  tl <- tolower(t)
  obs[[DET]][[paste0("dr_", t)]]  <- col_vec(mats$d_dr, t, DET, paste0("io_det.direct_req_cxi_", tl), VER_D, paste0("CxI_DR_2017_Detail col ", t))
  obs[[DET]][[paste0("trc_", t)]] <- col_vec(mats$d_tr_cxc, t, DET, paste0("io_det.total_req_cxc_", tl), VER_D, paste0("CxC_TR_2017_PRO_DET col ", t))
  obs[[DET]][[paste0("tri_", t)]] <- col_vec(mats$d_tr_ixi, t, DET, paste0("io_det.total_req_ixi_", tl), VER_D, paste0("IxI_TR_2017_PRO_DET col ", t))
}

# Derived: share of each commodity's domestic output sold as intermediate input to a technology's target
# industries (motor vehicles: io_drv.share_sales_to_mv_*; grid equipment: io_drv.share_sales_to_grid_detail ...).
# Use before redefinitions (producers' prices) includes imported inputs, so BEA's import matrix (before
# redefinitions, same year and level) is subtracted cell by cell to get domestically produced purchases;
# denominator = total commodity output (column T007). Noncomparable imports ("Other") and scrap/used goods
# ("Used") are not domestic commodities and are dropped.
share_obs <- function(m, imp, targets_fun, ind, ver, ser) {
  out <- lapply(sort(intersect(unique(m$year), unique(imp$year))), function(y) {
    u <- m[m$year == y, ]; im <- imp[imp$year == y, ]
    q <- u[u$col_code == "T007", c("row_code", "value")]
    core_r <- setdiff(unique(u$row_code[cs_bea_io_mne_is_core_code(u$row_code)]), c("Other", "Used"))
    core_c <- unique(u$col_code[cs_bea_io_mne_is_core_code(u$col_code)])
    U <- cs_bea_io_mne_to_matrix(u, core_r, core_c) - cs_bea_io_mne_to_matrix(im, core_r, core_c)
    U[U < 0] <- 0
    s <- cs_bea_io_mne_share_of_sales(U, targets_fun(core_c), q$value[match(core_r, q$row_code)])
    data.frame(code = s$code, year = y, value = s$share,
               status = ifelse(is.na(s$share), "not_applicable", ifelse(s$share == 0, "zero", "reported")))
  })
  mk(do.call(rbind, out), DRV, ind, ver, "share", "ratio", ser, ev = "derived")
}
share_inputs <- list(
  summary = list(m = mats$s_use_bef, imp = mats$s_imp, ver = VER_S,
                 ser = "derived from IOUse_Before_Redefinitions_PRO_1997-2023_Summary less ImportMatrices_Before_Redefinitions_SUM"),
  detail = list(m = mats$d_use_bef, imp = mats$d_imp, ver = VER_D,
                ser = "derived from IOUse_Before_Redefinitions_PRO_2017_Detail less ImportMatrices_Before_Redefinitions_DET_2017"))
for (sp in SHARE_SPECS) {
  si <- share_inputs[[sp$level]]
  if (is.null(si)) stop("io_targets share_of_sales level must be summary or detail: ", sp$indicator)
  obs[[DRV]][[sp$indicator]] <- share_obs(si$m, si$imp, function(c) cs_bea_io_mne_target_codes(c, sp$targets, sp$target_pattern),
                                          sp$indicator, si$ver, si$ser)
}

# Derived: Rasmussen backward / forward linkage indices from the published industry-by-industry total
# requirements (Leontief inverse), all industries.
ras_obs <- function(m, suffix, ver, ser) {
  r <- lapply(sort(unique(m$year)), function(y) {
    x <- m[m$year == y, ]
    codes <- unique(x$col_code[cs_bea_io_mne_is_core_code(x$col_code)])
    codes <- intersect(codes, x$row_code)
    L <- cs_bea_io_mne_to_matrix(x, codes, codes)
    cbind(cs_bea_io_mne_rasmussen(L), year = y)
  })
  r <- do.call(rbind, r)
  list(mk(transmute(r, code, year, value = backward_index, status = NA), DRV, paste0("io_drv.rasmussen_backward_", suffix), ver, "index (mean = 1)", "index", ser, ev = "derived"),
       mk(transmute(r, code, year, value = forward_index, status = NA), DRV, paste0("io_drv.rasmussen_forward_", suffix), ver, "index (mean = 1)", "index", ser, ev = "derived"))
}
rs <- ras_obs(mats$s_tr_ixi, "summary", VER_S_API, "derived from InputOutput TableID 61 (IxI total requirements)")
rd <- ras_obs(mats$d_tr_ixi, "detail", VER_D, "derived from IxI_TR_2017_PRO_DET")
obs[[DRV]] <- c(obs[[DRV]], rs, rd)

# QA: recompute detail 2017 direct and total requirements from after-redefinitions Make/Use and compare with
# BEA's published tables (checks parsing and the industry-technology algebra).
qa <- local({
  u <- mats$d_use_aft[mats$d_use_aft$year == 2017, ]; v <- mats$d_make_aft[mats$d_make_aft$year == 2017, ]
  ind <- unique(v$row_code[cs_bea_io_mne_is_core_code(v$row_code)])
  com <- unique(v$col_code[cs_bea_io_mne_is_core_code(v$col_code)])
  ind <- intersect(ind, u$col_code); com <- intersect(com, u$row_code)
  U <- cs_bea_io_mne_to_matrix(u, com, ind); V <- cs_bea_io_mne_to_matrix(v, ind, com)
  g <- u$value[u$row_code == "T008"][match(ind, u$col_code[u$row_code == "T008"])]
  q <- v$value[v$row_code == "T007"][match(com, v$col_code[v$row_code == "T007"])]
  g[is.na(g)] <- rowSums(V)[is.na(g)]; q[is.na(q)] <- colSums(V)[is.na(q)]
  rq <- cs_bea_io_mne_requirements(U, V, g, q, scrap = intersect(c("S00401"), com))
  pub_dr <- mats$d_dr[mats$d_dr$year == 2017, ]; pub_ixi <- mats$d_tr_ixi[mats$d_tr_ixi$year == 2017, ]
  DRp <- cs_bea_io_mne_to_matrix(pub_dr, com, ind); IXp <- cs_bea_io_mne_to_matrix(pub_ixi, ind, ind)
  data.frame(check = c("detail 2017 direct requirements CxI: max |recomputed - published|",
                       "detail 2017 total requirements IxI: max |recomputed - published|",
                       "detail 2017 total requirements IxI 3361MV-col check: recomputed L[336370,336111]",
                       "detail 2017 total requirements IxI: published L[336370,336111]"),
             value = c(max(abs(rq$B - DRp)), max(abs(rq$IxI - IXp)), rq$IxI["336370", "336111"], IXp["336370", "336111"]))
})
cs_write_table(cfg, qa, "qa", "bea_io_requirements_recompute.csv")
print(qa, row.names = FALSE)

# --- MNE: activities of U.S. affiliates of foreign MNEs + FDI position ---------------------------------------
if (!skip_mne) {

  series <- c("8" = "employment", "7" = "compensation", "6" = "value_added",
              "14" = "rd_expenditure", "4" = "sales", "10" = "exports_goods",
              "12" = "imports_goods", "1" = "total_assets")
  ubo_series <- c("8", "7", "6", "14", "4")
  calls <- list()
  for (s in names(series)) calls[[length(calls) + 1]] <- list(s = s, cl = "Industry", rd = "industry", cd = "series")
  for (s in ubo_series) {
    calls[[length(calls) + 1]] <- list(s = s, cl = "IndustrybyCountryofUBO", rd = "industry", cd = "country")
    calls[[length(calls) + 1]] <- list(s = s, cl = "CountryofUBObyIndustry", rd = "country", cd = "industry")
    calls[[length(calls) + 1]] <- list(s = s, cl = "CountryofUBO", rd = "country", cd = "series")
  }
  mne_long <- list()
  for (k in seq_along(calls)) {
    cl <- calls[[k]]
    params <- paste0("method=GetData&DataSetName=MNE&DirectionOfInvestment=inward&Classification=", cl$cl,
                     "&SeriesID=", cl$s, "&OwnershipLevel=0&NonbankAffiliatesOnly=0&Year=all&Country=all&Industry=all&GetFootnotes=yes")
    d <- bea_get(MNE, params, paste0("mne_inward_", cl$cl, "_s", cl$s, "_own0.json"))
    if (is.null(d) || !nrow(d)) { say("MNE: no data for ", cl$cl, " series ", cl$s); next }
    p <- cs_bea_io_mne_parse_mne(d, cl$rd, cl$cd)
    p$classification <- cl$cl; p$priority <- k
    p$source_series_id <- paste0("MNE inward ", cl$cl, " SeriesID=", cl$s, " OwnershipLevel=0 (majority-owned)")
    mne_long[[length(mne_long) + 1]] <- p
  }
  # FDI position in the United States (historical cost): DI-side classifications, all affiliates.
  fdi <- NULL
  for (cl in list(list(cl = "CountryByIndustry", rd = "country", cd = "industry"), list(cl = "IndustryByCountry", rd = "industry", cd = "country"),
                  list(cl = "Country", rd = "country", cd = "series"), list(cl = "Industry", rd = "industry", cd = "series"))) {
    d <- bea_get(MNE, paste0("method=GetData&DataSetName=MNE&DirectionOfInvestment=inward&Classification=", cl$cl,
                             "&SeriesID=22&Year=all&Country=all&Industry=all&GetFootnotes=yes"),
                 paste0("mne_inward_", cl$cl, "_s22.json"))
    if (is.null(d) || !nrow(d)) { say("FDI position: no data for ", cl$cl); next }
    p <- cs_bea_io_mne_parse_mne(d, cl$rd, cl$cd)
    p$classification <- cl$cl; p$priority <- 100 + length(mne_long)
    p$source_series_id <- paste0("MNE inward ", cl$cl, " SeriesID=22 (direct investment position, historical cost)")
    mne_long[[length(mne_long) + 1]] <- p
  }
  mne <- do.call(rbind, mne_long)
  cs_write_normalized(cfg, mne, MNE, "mne_inward_long")
  series_all <- c(series, "22" = "fdi_position")
  mne <- mne %>% filter(series_id %in% names(series_all), !is.na(year)) %>%
    mutate(indicator_id = paste0("amne_in.", series_all[series_id]),
           counterpart_geo_id = cs_bea_io_mne_counterpart(country_code)) %>%
    arrange(priority) %>%
    distinct(indicator_id, industry_code, counterpart_geo_id, year, .keep_all = TRUE)
  say("MNE series names: ", paste(unique(paste(mne$series_id, mne$series_name, sep = "=")), collapse = "; "))
  obs[[MNE]] <- list(cs_make_observations(data.frame(
    indicator_id = mne$indicator_id, classification_system = "NAICS", classification_version = "BEA ISI codes (NAICS-based)",
    classification_code = mne$industry_code, counterpart_geo_id = mne$counterpart_geo_id, period = mne$year,
    value = mne$value, unit = mne$unit, price_basis = ifelse(grepl("persons", mne$unit), "quantity", "nominal"),
    status = mne$status, source_id = MNE, source_series_id = mne$source_series_id, evidence_type = "observed",
    quality_flag = mne$quality_flag,
    quality_note = ifelse(is.na(mne$quality_note), paste0(mne$industry_label, " | UBO: ", mne$country_label),
                          paste0(mne$quality_note, " | ", mne$industry_label, " | UBO: ", mne$country_label)),
    stringsAsFactors = FALSE), defaults = list(geo_id = "USA", geo_level = "country", period_type = "annual",
    vintage = vintage, extraction_date = extraction_date)))
} else say("--skip-mne: MNE requests and bea_amne_inward observations skipped")

# --- write observations ---------------------------------------------------------------------------------------

for (src in c(SUM, DET, DRV, if (!skip_mne) MNE)) {
  o <- do.call(rbind, Filter(Negate(is.null), obs[[src]]))
  o <- o[!duplicated(o$observation_id), ]
  cs_write_observations(cfg, o, src)
  say(src, ": ", nrow(o), " observations, ", length(unique(o$indicator_id)), " indicators")
}
say("done in ", round(as.numeric(difftime(Sys.time(), t0, units = "mins")), 1), " min")
