# Write each cell's competitive position (methodology 0.6.0) into the contexts of one or more sets, derived from the
# AIB strategic position table with ips_derive_position() (R/industrial_policy/ips_position.R):
#   position_cp_ratio      the country's competitive_position_score / the highest score of any country in the cell
#   position_export_ratio  its world export share (trade_benchmark_share) / the highest share in the cell
#   position_ratio         the mean of the two (the score ratio alone when the share is missing)
#   position_momentum      trade_momentum_score
#   competitive_position, position_source = "derived"
# Rows whose position_source is "analyst" are kept as they are (manual overrides survive a rerun).
#
# Inputs (environment): OPSI_IPS_NEED_TABLE  strategic_position_tbl.csv (scripts/26 output)
# Usage: Rscript scripts/utils/ips_assign_positions.R us_pilot jpn kor
repo_root <- normalizePath(file.path(dirname(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])), "..", ".."),
                           winslash = "/")
source(file.path(repo_root, "scripts", "utils", "industrial_policy_io.R"))
ips_source_engine(repo_root)
onto <- ips_read_config(repo_root)
sets <- commandArgs(trailingOnly = TRUE)
if (!length(sets)) stop("Name one or more sets (us_pilot, jpn, kor).")
tb <- Sys.getenv("OPSI_IPS_NEED_TABLE"); if (!nzchar(tb)) stop("OPSI_IPS_NEED_TABLE is not set")
sp <- utils::read.csv(tb, stringsAsFactors = FALSE, check.names = FALSE)
sp$score <- suppressWarnings(as.numeric(sp$competitive_position_score))
sp$share <- suppressWarnings(as.numeric(sp$trade_benchmark_share))
top <- stats::aggregate(score ~ tech + supply_chain, data = sp[!is.na(sp$score), ], FUN = max); names(top)[3] <- "top"
tops <- stats::aggregate(share ~ tech + supply_chain, data = sp[!is.na(sp$share), ], FUN = max); names(tops)[3] <- "top_share"
sp <- merge(merge(sp, top, by = c("tech", "supply_chain"), all.x = TRUE), tops, by = c("tech", "supply_chain"), all.x = TRUE)
params <- onto$methodology$competitive_position

for (set in sets) {
  path <- file.path(repo_root, "data", "reference", "industrial_policy", set, "contexts.csv")
  cx <- utils::read.csv(path, stringsAsFactors = FALSE, check.names = FALSE, colClasses = "character", na.strings = character(0))
  for (cl in c("competitive_position", "position_source", "position_ratio", "position_cp_ratio", "position_export_ratio", "position_momentum")) {
    if (is.null(cx[[cl]])) cx[[cl]] <- ""
  }
  n <- 0L
  for (i in seq_len(nrow(cx))) {
    if (identical(cx$position_source[i], "analyst")) next
    h <- sp[sp$iso3 == cx$country[i] & sp$tech == cx$tech[i] & sp$supply_chain == cx$stage[i], , drop = FALSE]
    cpr <- if (nrow(h) && !is.na(h$score[1]) && !is.na(h$top[1]) && h$top[1] > 0) h$score[1] / h$top[1] else NA_real_
    exr <- if (nrow(h) && !is.na(h$share[1]) && !is.na(h$top_share[1]) && h$top_share[1] > 0) h$share[1] / h$top_share[1] else NA_real_
    ratio <- if (is.na(cpr)) NA_real_ else if (is.na(exr)) cpr else mean(c(cpr, exr))
    mom <- if (nrow(h)) suppressWarnings(as.numeric(h$trade_momentum_score[1])) else NA_real_
    pos <- ips_derive_position(ratio, mom, cx$maturity[i], params)
    cx$competitive_position[i] <- if (is.na(pos)) "" else pos
    cx$position_source[i] <- if (is.na(pos)) "" else "derived"
    cx$position_ratio[i] <- if (is.na(ratio)) "" else sprintf("%.3f", ratio)
    cx$position_cp_ratio[i] <- if (is.na(cpr)) "" else sprintf("%.3f", cpr)
    cx$position_export_ratio[i] <- if (is.na(exr)) "" else sprintf("%.3f", exr)
    cx$position_momentum[i] <- if (is.na(mom)) "" else sprintf("%.3f", mom)
    n <- n + !is.na(pos)
  }
  # quote only where needed (the house style of these reference CSVs)
  q <- function(v) ifelse(grepl('[",\n]', v), paste0('"', gsub('"', '""', v), '"'), v)
  lines <- c(paste(names(cx), collapse = ","), apply(cx, 1, function(r) paste(q(r), collapse = ",")))
  con <- file(path, open = "wb"); writeLines(lines, con, sep = "\n"); close(con)
  message(set, ": ", n, " of ", nrow(cx), " cells have a position; ", paste(names(table(cx$competitive_position)), table(cx$competitive_position), sep = "=", collapse = " "))
}
