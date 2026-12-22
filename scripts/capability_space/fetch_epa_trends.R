# Industrial Capability Space: EPA Automotive Trends (WS6 physical/product performance context).
# Downloads the current Trends report PDF and the model-year detailed fuel economy and technology CSV,
# parses report Tables 2.1, 3.1, 3.3 and 4.2 and the model-type production volumes, and writes
# outputs/capability_space/observations/epa_auto_trends.csv.gz.
#
# The fleet-level 1975-latest series (incl. production share by manufacturer by year) is otherwise only in
# EPA's Qlik "Explore the Automotive Trends Data" app, which has no scriptable export; this script uses the
# published report tables instead. Manufacturer x powertrain production is for the one model year whose
# detailed CSV EPA posts.
#
# URLs change with each edition: override with OPSI_EPA_TRENDS_REPORT_URL / OPSI_EPA_TRENDS_DETAIL_URL.
# Run: Rscript scripts/capability_space/fetch_epa_trends.R

local({
  fa <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  here <- if (length(fa)) dirname(normalizePath(sub("^--file=", "", fa[1]))) else getwd()
  source(file.path(here, "..", "utils", "capability_space_io.R"))
})
root <- cs_find_root()
cfg <- cs_config(root)
cs_source_engine(root)
if (!requireNamespace("pdftools", quietly = TRUE)) stop("Package 'pdftools' is required.")

source_id <- "epa_auto_trends"
report_label <- "EPA-420-R-26-001 (2025 EPA Automotive Trends Report, Feb 2026)"
report_url <- Sys.getenv("OPSI_EPA_TRENDS_REPORT_URL",
                         "https://www.epa.gov/system/files/documents/2026-02/420r26001.pdf")
detail_url <- Sys.getenv("OPSI_EPA_TRENDS_DETAIL_URL",
                         "https://www.epa.gov/system/files/other-files/2026-05/model-year-2024-fuel-economy-and-technology-data.csv")

vintage <- cs_vintage()
pdf <- cs_download(cfg, source_id, report_url, basename(report_url), vintage = vintage)
csv <- cs_download(cfg, source_id, detail_url, basename(detail_url), vintage = vintage)
if (is.na(pdf) || is.na(csv)) stop("Download failed; see ", cs_path(cfg, "qa", "acquisition_log.tsv"))

pages <- pdftools::pdf_text(pdf)
report <- cs_epa_parse_report(pages)
detail <- utils::read.csv(csv, check.names = FALSE, stringsAsFactors = FALSE, fileEncoding = "UTF-8-BOM",
                          colClasses = "character")
mt <- cs_epa_model_types(detail)
mfr_pt <- cs_epa_mfr_powertrain(mt)

# Reconciliation: model-type volumes vs report Table 2.1 production; derived powertrain shares vs Table 4.2.
my <- unique(mt$model_year)
stopifnot(length(my) == 1)
t21 <- report$value[report$table_id == "t2_1" & report$key == my & report$column == "production_thousand"]
tot <- sum(mt$volume)
gap <- abs(tot / 1000 - t21) / t21
cs_log(cfg, source_id, sprintf("MY%s detail volume %.0f vs Table 2.1 %.0f thousand (gap %.2f%%)", my, tot, t21, 100 * gap))
if (gap > 0.01) stop("Detailed CSV volume differs from Table 2.1 by more than 1%")
sh <- tapply(mt$volume, mt$powertrain, sum) / tot * 100
t42 <- report[report$table_id == "t4_2" & report$key == my, ]
chk <- c(BEV = t42$value[t42$column == "bev"], PHEV = t42$value[t42$column == "phev"],
         HEV = sum(t42$value[t42$column %in% c("mild_hybrid", "strong_hybrid")]))
for (k in names(chk)) {
  cs_log(cfg, source_id, sprintf("MY%s %s share derived %.1f%% vs Table 4.2 %.1f%%", my, k, sh[[k]], chk[[k]]))
  if (abs(sh[[k]] - chk[[k]]) > 0.2) stop("Derived ", k, " share does not match Table 4.2")
}

obs <- cs_epa_trends_observations(report, mfr_pt, vintage = vintage,
                                  extraction_date = format(Sys.Date(), "%Y-%m-%d"), report_label = report_label,
                                  source_id = source_id)

# Validate against the schema and the registry fragment for this source.
frag <- yaml::read_yaml(file.path(cs_path(cfg, "sources"), paste0(source_id, ".yml")))
ind <- data.frame(indicator_id = vapply(frag$indicators, `[[`, character(1), "indicator_id"))
issues <- rbind(
  cs_validate_table(obs, "observations", cfg$schema, cfg$vocab,
                    tables = list(indicators = ind, sources = data.frame(source_id = source_id))),
  cs_check_observations(obs, ind)
)
if (nrow(issues)) print(issues)
if (any(issues$severity == "error")) stop("Validation errors; observations not written.")

cs_write_observations(cfg, obs, source_id)
