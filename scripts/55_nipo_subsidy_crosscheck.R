# Cross-check a country subsidy ledger against GTA NIPO (docs/subsidy-comparison-methodology.md, quality checks).
#
# Reads the NIPO workbook (default: the newest data/raw/GTA NIPO - <Month> <Year>.xlsx, or OPSI_NIPO_XLSX) and the
# country's ledger (config/<iso>_subsidies/awards.csv, or the Australian build's records), keeps NIPO subsidy entries
# implemented by that country at national level or through national financial institutions, flagged Energy, Low
# Carbon Technology or Minerals, announced or implemented 2018-2025, and marks each as matched when a beneficiary firm
# or a distinctive title word appears in the ledger's recipients, programmes or projects. Unmatched entries with a
# reported subsidy size are the review list.
#
# Output: <out>/nipo_check_<iso>.csv (entry, title, type, level, dates, beneficiary, size USD m, matched, match_on).
# Usage:   Rscript scripts/55_nipo_subsidy_crosscheck.R --country fra
# Environment: OPSI_NIPO_XLSX, OPSI_SUBSIDY_CHART_DIR (default data/processed/subsidy_comparison)

repo_root <- local({
  fa <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  starts <- c(if (length(fa)) dirname(sub("^--file=", "", fa[1])), getwd())
  for (start in starts) {
    d <- normalizePath(start, winslash = "/", mustWork = FALSE)
    repeat {
      if (dir.exists(file.path(d, "config", "aus_subsidies"))) return(d)
      if (dirname(d) == d) break
      d <- dirname(d)
    }
  }
  stop("Cannot find the repo root (a folder holding config/aus_subsidies).")
})
args <- commandArgs(trailingOnly = TRUE)
iso <- { i <- match("--country", args); if (is.na(i) || i == length(args)) stop("Usage: --country <iso3>") else tolower(args[i + 1]) }
names_all <- c(usa = "United States of America", aus = "Australia", jpn = "Japan", kor = "Republic of Korea", can = "Canada", deu = "Germany",
               fra = "France", ita = "Italy", gbr = "United Kingdom", ind = "India", bra = "Brazil", arg = "Argentina", mex = "Mexico",
               idn = "Indonesia", sau = "Saudi Arabia", zaf = "South Africa", tur = "T\u00fcrkiye",
               eu = "European Union", chn = "China")
out_dir <- Sys.getenv("OPSI_SUBSIDY_CHART_DIR", file.path(repo_root, "data", "processed", "subsidy_comparison"))
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
nipo_f <- Sys.getenv("OPSI_NIPO_XLSX", "")
if (!nzchar(nipo_f)) {
  cand <- Sys.glob(file.path(repo_root, "data", "raw", "GTA NIPO - *.xlsx"))
  if (!length(cand)) stop("No NIPO workbook in data/raw; set OPSI_NIPO_XLSX")
  nipo_f <- cand[which.max(file.mtime(cand))]
}
message("NIPO: ", basename(nipo_f))
nipo <- as.data.frame(readxl::read_excel(nipo_f, col_types = "text", .name_repair = "minimal"))
juris <- names_all[[iso]]
lvl_col <- grep("^Level of Government", names(nipo), value = TRUE)[1]
truthy <- function(x) toupper(x) %in% c("TRUE", "1")
as_day <- function(x) {   # readxl hands dates over as Excel serial numbers when columns are read as text
  n <- suppressWarnings(as.numeric(x))
  ifelse(!is.na(n), format(as.Date(n, origin = "1899-12-30")), substr(x, 1, 10))
}
nipo[["Announcement Date"]] <- as_day(nipo[["Announcement Date"]]); nipo[["Implementation Date"]] <- as_day(nipo[["Implementation Date"]])
yr <- function(x) suppressWarnings(as.integer(substr(x, 1, 4)))
# EU-level measures are entered once per member state (Implementing Jurisdiction = each member state) at level
# "Supra-national"; the Entry ID de-duplication below keeps one row per measure.
in_scope <- if (iso == "eu") nipo[[lvl_col]] == "Supra-national" & grepl("^EU", nipo$Title) else
  nipo[["Implementing Jurisdiction"]] %in% c(juris, sub("Republic of Korea", "South Korea", juris)) & nipo[[lvl_col]] %in% c("National", "NFI")
x <- nipo[in_scope & truthy(nipo[["Is Subsidy"]]) &
            (truthy(nipo[["Sector: Energy"]]) | truthy(nipo[["Sector: Low Carbon Technology"]]) | truthy(nipo[["Sector: Minerals"]])), , drop = FALSE]
y <- pmax(yr(x[["Announcement Date"]]), yr(x[["Implementation Date"]]), na.rm = TRUE)
x <- x[!is.na(y) & y >= 2018 & y <= 2025, , drop = FALSE]
x <- x[!duplicated(x[["Entry ID"]]), , drop = FALSE]
if (iso == "eu") x <- x[!duplicated(paste(x$Title, x[["Announcement Date"]])), , drop = FALSE]   # one row per EU measure

# The ledger's text: recipients, programmes, projects.
led_f <- file.path(repo_root, "config", paste0(iso, "_subsidies"), "awards.csv")
if (iso == "aus") led_f <- file.path(repo_root, "data", "processed", "aus_subsidies", "aus_subsidy_records.csv")
led <- utils::read.csv(led_f, colClasses = "character", check.names = FALSE, na.strings = character(0))
hay <- tolower(paste(led$recipient, led$program, led$project, led$activity, collapse = " | "))
stop_words <- c("the", "and", "for", "of", "to", "in", "a", "on", "with", "aid", "state", "support", "scheme", "grant", "loan", "programme", "program",
                "project", "projects", "government", "national", "france", "french", "germany", "german", "canada", "canadian", "japan", "korea",
                "subsidy", "subsidies", "eu", "european", "commission", "approves", "approved", "million", "billion", "eur", "usd", "new", "fund",
                "investment", "investments", "energy", "plan", "measure", "under", "from", "into", "its", "their", "sa")
match_one <- function(firms, title) {
  f <- trimws(unlist(strsplit(ifelse(is.na(firms), "", firms), "[,;]")))
  f <- f[nchar(f) >= 3]
  for (z in f) { key <- tolower(sub(" (SA|SAS|AG|GmbH|Ltd|Inc|Co|plc|SE)\\.?$", "", z)); if (nzchar(key) && grepl(key, hay, fixed = TRUE)) return(paste0("firm: ", z)) }
  w <- unique(tolower(unlist(strsplit(gsub("[^A-Za-z0-9 ]", " ", title), " +"))))
  w <- w[nchar(w) >= 5 & !w %in% stop_words]
  hits <- w[vapply(w, function(k) grepl(paste0("\\b", k, "\\b"), hay, perl = TRUE), logical(1))]
  if (length(hits) >= 2) paste0("title words: ", paste(utils::head(hits, 3), collapse = ", ")) else ""
}
x$match_on <- mapply(match_one, x[["Firm: Beneficiary"]], x$Title)
res <- data.frame(entry_id = x[["Entry ID"]], title = x$Title, type = x[["GTA Intervention Type"]], level = x[[lvl_col]],
                  announced = substr(x[["Announcement Date"]], 1, 10), implemented = substr(x[["Implementation Date"]], 1, 10),
                  beneficiary = x[["Firm: Beneficiary"]], size_usd_m = suppressWarnings(as.numeric(x[["Size of Subsidy (USD Million)"]])),
                  matched = nzchar(x$match_on), match_on = x$match_on, url = x$URL, stringsAsFactors = FALSE)
res <- res[order(res$matched, -ifelse(is.na(res$size_usd_m), 0, res$size_usd_m)), ]
utils::write.csv(res, file.path(out_dir, paste0("nipo_check_", iso, ".csv")), row.names = FALSE)
um <- res[!res$matched, ]
message(sprintf("%s: %d NIPO national/NFI energy-minerals subsidy entries 2018-2025; %d matched; %d unmatched (%d with a size, USD %.0fm)",
                toupper(iso), nrow(res), sum(res$matched), nrow(um), sum(!is.na(um$size_usd_m)), sum(um$size_usd_m, na.rm = TRUE)))
