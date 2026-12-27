# Economic impact, step 1: US supply-chain multipliers per $ of purchases, by BEA detail commodity (2017 benchmark tables,
# imports netted out), with jobs at the latest compensation per worker. Method: docs/portfolio/ECONOMIC_IMPACT.md.
#
# Inputs (BEA, public domain; fetched by the Industrial Capability Space module, scripts/capability_space/fetch_bea*.R). Point
# OPSI_BEA_IO_DIR at its outputs/capability_space folder (normalized/bea_io_detail, normalized/bea_nipa_industry_employment,
# observations/bea_nipa_industry_employment.csv.gz).
# Writes config/portfolio/pilot_us/economy/io_multipliers.csv and io_multipliers_check.csv.
#
# Usage: OPSI_BEA_IO_DIR=<capability_space outputs> Rscript scripts/68_build_io_multipliers.R

repo_root <- local({
  fa <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  starts <- c(if (length(fa)) dirname(sub("^--file=", "", fa[1])), getwd())
  for (start in starts) {
    d <- normalizePath(start, winslash = "/", mustWork = FALSE)
    repeat { if (dir.exists(file.path(d, "R", "portfolio"))) return(d); if (dirname(d) == d) break; d <- dirname(d) }
  }
  stop("Cannot find the repo root.")
})
source(file.path(repo_root, "R", "economy", "pm_economy.R"))
src <- Sys.getenv("OPSI_BEA_IO_DIR", file.path(repo_root, "outputs", "capability_space"))
if (!dir.exists(file.path(src, "normalized", "bea_io_detail"))) stop("BEA tables not found; set OPSI_BEA_IO_DIR (see the header)")
out <- file.path(repo_root, "config", "portfolio", "pilot_us", "economy"); dir.create(out, recursive = TRUE, showWarnings = FALSE)
YEAR <- 2017L
rd <- function(n) { x <- utils::read.csv(gzfile(file.path(src, "normalized", "bea_io_detail", paste0(n, ".csv.gz"))), colClasses = c(row_code = "character", col_code = "character"))
  x[x$year == YEAR, c("row_code", "col_code", "value")] }
use <- rd("io_detail_use_before_redefinitions_pro"); make <- rd("io_detail_make_before_redefinitions"); imp <- rd("io_detail_import_matrix_before_redefinitions")
io <- pme_io_model(use, make, imp)

# compensation per FTE ($ thousand), latest year, by BEA summary industry
nip <- utils::read.csv(gzfile(file.path(src, "observations", "bea_nipa_industry_employment.csv.gz")), colClasses = "character")
nip <- nip[nip$indicator_id %in% c("bea_nipa.compensation", "bea_nipa.fte_employees"), ]
py <- max(nip$period[nip$indicator_id == "bea_nipa.fte_employees"]); nip <- nip[nip$period == py, ]
val <- function(ind) { z <- nip[nip$indicator_id == ind, ]; stats::setNames(as.numeric(z$value), z$classification_code) }
cc <- val("bea_nipa.compensation"); ff <- val("bea_nipa.fte_employees")
map <- utils::read.csv(gzfile(file.path(src, "normalized", "bea_nipa_industry_employment", "line_to_gdp_code.csv.gz")), colClasses = "character")
map <- unique(map[nzchar(map$gdp_code) & map$line_code %in% intersect(names(cc), names(ff)), c("line_code", "gdp_code")])
map$cpf <- cc[map$line_code] / ff[map$line_code]     # $m / thousand workers = $ thousand per worker
# BEA composite codes -> the detail-code prefixes they cover
comp <- list("111CA" = c("111", "112"), "113FF" = c("113", "114", "115"), "311FT" = c("311", "312"), "313TT" = c("313", "314"), "315AL" = c("315", "316"),
             "3361MV" = c("3361", "3362", "3363"), "3364OT" = c("3364", "3365", "3366", "3369"), "487OS" = c("487", "488", "48A", "491", "492"), "521CI" = c("521", "522", "52A"),
             "532RL" = c("532", "533"), "5412OP" = c("5412", "5413", "5414", "5416", "5417", "5418", "5419"), "711AS" = c("711", "712"),
             "4A0" = c("444", "446", "447", "448", "454", "4B0"), "GSL" = c("GSLG", "S002"), "GFG" = "S005", "GFE" = "S001", "42" = "42", "31ND" = "31", "33DG" = "33")
tab <- do.call(rbind, lapply(seq_len(nrow(map)), function(i) data.frame(prefix = comp[[map$gdp_code[i]]] %||% map$gdp_code[i], cpf = map$cpf[i])))
tab <- tab[!duplicated(tab$prefix) & is.finite(tab$cpf), ]
all_cpf <- unname(cc[["private_industries"]] / ff[["private_industries"]])
cpf <- pme_match_prefix(io$industries, tab$prefix, tab$cpf, all_cpf)
unm <- io$industries[!vapply(io$industries, function(z) any(startsWith(z, tab$prefix)), logical(1))]
m <- pme_commodity_multipliers(io, cpf); mi <- pme_commodity_multipliers(io, cpf, "investment")

# checks: value added + imports of $1 of final purchases must equal $1 (accounting identity); total output of BEA's own
# requirements (imports not netted) must exceed ours; economy-wide value added over output
x_all <- io$L %*% sweep(io$D, 2, io$dom_share, "*")
imp_int <- { M <- imp[!grepl("^T0", imp$row_code) & imp$col_code %in% io$industries, ]; tapply(M$value, factor(M$col_code, io$industries), sum, na.rm = TRUE) }
imp_int[is.na(imp_int)] <- 0; tax <- 1 - io$va - (tapply(use$value[!grepl("^(T0|V0)", use$row_code)], factor(use$col_code[!grepl("^(T0|V0)", use$row_code)], io$industries), sum, na.rm = TRUE) / io$output)
leak <- as.numeric(crossprod(x_all, imp_int / io$output)) + (1 - m$dom_share)
tr <- rd("io_detail_total_requirements_ixc"); tr <- tr[tr$row_code %in% io$industries, ]; bea <- tapply(tr$value, tr$col_code, sum, na.rm = TRUE)
chk <- data.frame(bea_code = m$bea_code, va_plus_imports = m$va + leak, our_output_multiplier = colSums(io$L %*% io$D), bea_total_requirements = as.numeric(bea[m$bea_code]))
made <- m$dom_share > 0
bad <- made & abs(chk$va_plus_imports - 1) > 0.02
message(sprintf("%d industries, %d commodities; compensation per worker for %s; %d industries without a matching prefix (%s)", length(io$industries), nrow(m), py, length(unm), paste(unm, collapse = " ")))
message(sprintf("identity value added + imports = 1: max gap %.4f over %d commodities (%d above 2%%); max input-balance gap %.4f", max(abs(chk$va_plus_imports[made] - 1)), sum(made), sum(bad), max(abs(tax[io$output > 0]), na.rm = TRUE)))
if (any(chk$our_output_multiplier[made] > chk$bea_total_requirements[made] * 1.02, na.rm = TRUE)) message("NOTE: domestic multiplier exceeds BEA total requirements for ", sum(chk$our_output_multiplier[made] > chk$bea_total_requirements[made] * 1.02, na.rm = TRUE), " commodities")
if (sum(bad) > 0) print(utils::head(chk[bad, ], 12), row.names = FALSE)
m <- rbind(cbind(purpose = "intermediate", m), cbind(purpose = "investment", mi))
m[, -(1:2)] <- signif(m[, -(1:2)], 5); m$io_year <- YEAR; m$wage_year <- py
utils::write.csv(m, file.path(out, "io_multipliers.csv"), row.names = FALSE)
chk[, -1] <- signif(chk[, -1], 5); utils::write.csv(chk, file.path(out, "io_multipliers_check.csv"), row.names = FALSE)
print(m[m$bea_code %in% c("325180", "331420", "221100", "233230", "33329A", "333994", "541300", "335991", "335911"), ], row.names = FALSE)
cat("Wrote", file.path(out, "io_multipliers.csv"), "\n")
