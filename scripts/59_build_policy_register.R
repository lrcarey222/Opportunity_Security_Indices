# Policy register build (docs/policy_register.md): one list of policies shared by the NIPO policy count, Industrial
# Policy Strength and the subsidy-value ledgers, with links between the three sources' units.
#
# Reads
#   --nipo     GTA NIPO workbook (xlsx); entries from advanced economies announced since --start are grouped into policies
#   data/reference/policy_register/   nipo_policy_families.csv, nipo_policy_names.csv, nipo_policy_novelty.csv,
#              us_tax_expenditure_map.csv, ledger_programme_map.csv, policy_links_manual.csv
#   data/reference/industrial_policy/<set>/records.yml, nipo_screen.csv and nipo_screen_register.csv (IPS records and
#              their NIPO links; the second screen holds the register's policies, scripts/utils/ips_register_screen.py)
#   --ips-dir  IPS outputs (<set>/policy_scores.csv from scripts/44)
#   --fiscal   programme-level subsidy rows (country, year, scope, tech, usd2024, program, source): the subsidy-comparison
#              basis, e.g. charts/2026_year_in_review data/processed/05_industrial_policy/fiscal_rows.csv
#   --fs-dir   federal spending tracker outputs (file_b_lines.csv, scripts/48): splits US obligations by IPS record or account
#   --ledger-dir  folder holding <iso>_subsidies/<iso>_subsidy_records.csv (scripts/51-52): carries ledger programmes' IPS ids
# Writes, to --out (default data/processed/policy_register):
#   policy_register.csv          every unit (NIPO policy, IPS record, funding programme, aggregate) with its measures
#   policy_links.csv             links between units (same / part_of / contains), with their source
#   statement_policies.csv       the statement's NIPO policies with linked strength and dollars rolled up
#   nipo_entry_policy.csv        every advanced-economy NIPO entry since --start with its policy
#   funding_attribution.csv      each subsidy row with the policy that owns it
#   funding_reconciliation.csv   dollars by attribution type (sums to the subsidy-comparison basis)
#   link_candidates.csv          fuzzy name matches between NIPO policies and funding programmes, for review
#   ips_granularity_worklist.csv IPS records that bundle several NIPO policies or are split across one
#
# Usage: Rscript scripts/59_build_policy_register.R --nipo <xlsx> --fiscal <csv> --fs-dir <dir> --ledger-dir <dir>
#                [--ips-dir <dir>] [--out <dir>] [--start 2025-01-01] [--as-of YYYY-MM-DD] [--window 2024:2025]

repo_root <- local({
  fa <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  starts <- c(if (length(fa)) dirname(sub("^--file=", "", fa[1])), getwd())
  for (start in starts) {
    d <- normalizePath(start, winslash = "/", mustWork = FALSE)
    repeat {
      if (dir.exists(file.path(d, "data", "reference", "policy_register"))) return(d)
      if (dirname(d) == d) break
      d <- dirname(d)
    }
  }
  stop("Cannot find the repo root (a folder holding data/reference/policy_register).")
})
source(file.path(repo_root, "R", "policy_register", "pr_nipo.R"))
source(file.path(repo_root, "R", "policy_register", "pr_register.R"))

args <- commandArgs(trailingOnly = TRUE)
opt <- function(name, default = NULL) {
  i <- match(paste0("--", name), args)
  if (is.na(i)) return(default)
  args[i + 1]
}
need <- function(name) { v <- opt(name); if (is.null(v)) stop("--", name, " is required"); v }
nipo_path <- need("nipo"); fiscal_path <- need("fiscal"); fs_dir <- need("fs-dir"); ledger_dir <- need("ledger-dir")
ips_dir <- opt("ips-dir", file.path(repo_root, "data", "processed", "industrial_policy"))
out_dir <- opt("out", file.path(repo_root, "data", "processed", "policy_register"))
start <- as.Date(opt("start", "2025-01-01")); as_of <- as.Date(opt("as-of", as.character(Sys.Date())))
window <- eval(parse(text = opt("window", "2024:2025")))
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

ref <- file.path(repo_root, "data", "reference", "policy_register")
rd <- function(f) utils::read.csv(f, colClasses = "character", check.names = FALSE, na.strings = character(0), fileEncoding = "UTF-8-BOM")
wcsv <- function(x, f) utils::write.csv(x, file.path(out_dir, f), row.names = FALSE, na = "", fileEncoding = "UTF-8")
num <- function(x) { v <- suppressWarnings(as.numeric(x)); v[is.na(v)] <- 0; v }

# ---- NIPO -> policies -------------------------------------------------------------------------------------------
tmp <- tempfile(fileext = ".xlsx"); invisible(file.copy(nipo_path, tmp))   # a copy: OneDrive and Excel lock workbooks
nipo <- as.data.frame(readxl::read_excel(tmp, col_types = "text"), check.names = FALSE)
u <- pr_prep_nipo(nipo, start = start, as_of = as_of)
u <- pr_name_nipo(pr_group_nipo(u, rd(file.path(ref, "nipo_policy_families.csv"))), rd(file.path(ref, "nipo_policy_names.csv")))
u$in_statement_scope <- pr_statement_scope(u)
st <- u[u$in_statement_scope, , drop = FALSE]
novelty <- rd(file.path(ref, "nipo_policy_novelty.csv"))
nipo_units <- pr_nipo_units(st, novelty)
unused_nov <- setdiff(paste(novelty$implementer, novelty$policy_name), paste(nipo_units$scope, nipo_units$policy_name))
if (length(unused_nov)) warning("Novelty rows matching no policy: ", paste(unused_nov, collapse = "; "))
st$policy_id <- nipo_units$policy_id[match(st$policy_key, nipo_units$policy_key)]

# ---- IPS records, screens and scores ----------------------------------------------------------------------------
ips_ref <- file.path(repo_root, "data", "reference", "industrial_policy")
sets <- basename(list.dirs(ips_ref, recursive = FALSE))
sets <- sets[file.exists(file.path(ips_ref, sets, "records.yml"))]
ips_yaml <- lapply(stats::setNames(sets, sets), function(s) yaml::read_yaml(file.path(ips_ref, s, "records.yml"))$records)
ips_techs <- unique(do.call(rbind, lapply(unlist(unname(ips_yaml), recursive = FALSE), function(r) {
  t <- unique(vapply(r[["mappings"]], function(m) as.character(m[["tech"]]), character(1)))
  if (length(t)) data.frame(policy_id = r[["policy_id"]], tech = t, stringsAsFactors = FALSE)
})))
records <- do.call(rbind, lapply(sets, function(s) {
  y <- ips_yaml[[s]]
  if (!length(y)) return(NULL)
  g <- function(r, k) { v <- r[[k]]; if (is.null(v)) NA_character_ else as.character(v)[1] }
  data.frame(set = s, policy_id = vapply(y, g, "", "policy_id"), policy_name = vapply(y, g, "", "policy_name"),
             country = vapply(y, g, "", "country"), package_id = vapply(y, g, "", "package_id"),
             announcement_date = vapply(y, g, "", "announcement_date"), status = vapply(y, g, "", "status"),
             instrument_archetype = vapply(y, g, "", "instrument_archetype"), stringsAsFactors = FALSE)
}))
# nipo_screen.csv (entries linked to cells) and nipo_screen_register.csv (the register's policies, scripts/utils/ips_register_screen.py)
screens <- do.call(rbind, lapply(sets, function(s) do.call(rbind, lapply(c("nipo_screen.csv", "nipo_screen_register.csv"), function(fn) {
  f <- file.path(ips_ref, s, fn)
  if (!file.exists(f)) return(NULL)
  x <- rd(f); x[, c("entry_id", "decision", "record_id"), drop = FALSE]
}))))
scores <- do.call(rbind, lapply(sets, function(s) {
  f <- file.path(ips_dir, s, "policy_scores.csv")
  if (!file.exists(f)) { message("No IPS scores for ", s, " (", f, ")"); return(NULL) }
  x <- rd(f); data.frame(policy_id = x$policy_id, country = x$country, tech = x$tech, stage = x$stage,
                         final_score = suppressWarnings(as.numeric(x$final_score)), stringsAsFactors = FALSE)
}))
ips_units <- pr_ips_units(records, scores)
ips_units$novelty <- ifelse(!is.na(ips_units$announcement_date) & as.Date(substr(ips_units$announcement_date, 1, 10)) >= start,
                            "New policy", "Existing policy (announced before the window)")

entry_policy <- data.frame(entry_id = as.character(st[["Entry ID"]]), policy_id = st$policy_id, stringsAsFactors = FALSE)
links_ips <- pr_link_nipo_ips(entry_policy, screens)

# ---- Funding ----------------------------------------------------------------------------------------------------
fiscal <- rd(fiscal_path)
fiscal$usd2024 <- num(fiscal$usd2024); fiscal$year <- as.integer(fiscal$year)
# US obligations: the comparison aggregates File B lines by year x scope x archetype x tech x stage x legislation; split each
# aggregate back over its lines in proportion to obligations, keyed by the line's IPS record(s) or federal account.
b <- utils::read.csv(file.path(fs_dir, "file_b_lines.csv"), colClasses = "character", check.names = FALSE)
b <- b[b$counts_as_support %in% c("TRUE", "True") & !startsWith(b$federal_account_symbol, "020-"), , drop = FALSE]
b$o <- num(b$obligations)
b$key <- ifelse(nzchar(b$ips_records), b$ips_records, b$federal_account_name)
grp <- function(x) paste(x$fiscal_year, x$scope, x$archetype, x$tech, x$stage, x$legislation, sep = "\r")
us_ob <- fiscal$source == "US tracker obligations"
fu <- fiscal[us_ob, , drop = FALSE]
fu_g <- paste(fu$year, fu$scope, fu$archetype, fu$tech, fu$stage, fu$program, sep = "\r")
bk <- stats::aggregate(o ~ g + key, data = data.frame(g = grp(b), key = b$key, o = b$o), FUN = sum)
bt <- stats::aggregate(o ~ g, data = bk, FUN = sum)
split_rows <- do.call(rbind, lapply(seq_len(nrow(fu)), function(i) {
  k <- bk[bk$g == fu_g[i] & bk$o != 0, , drop = FALSE]
  tot <- bt$o[match(fu_g[i], bt$g)]
  if (!nrow(k) || is.na(tot) || tot == 0) return(transform(fu[i, , drop = FALSE], program = paste(fu$program[i], "(unsplit)")))
  out <- fu[rep(i, nrow(k)), , drop = FALSE]
  out$usd2024 <- fu$usd2024[i] * k$o / tot; out$program <- k$key
  # lines tagged with several IPS records: equal shares
  do.call(rbind, lapply(seq_len(nrow(out)), function(j) {
    ids <- strsplit(out$program[j], ";", fixed = TRUE)[[1]]
    if (length(ids) == 1) return(out[j, , drop = FALSE])
    r <- out[rep(j, length(ids)), , drop = FALSE]; r$program <- trimws(ids); r$usd2024 <- out$usd2024[j] / length(ids); r
  }))
}))
fiscal2 <- rbind(fiscal[!us_ob, , drop = FALSE], split_rows)
stopifnot(abs(sum(fiscal2$usd2024) - sum(fiscal$usd2024)) < 1)

ledger_files <- list.files(ledger_dir, pattern = "_subsidy_records\\.csv$", recursive = TRUE, full.names = TRUE)
ledger_map <- do.call(rbind, lapply(ledger_files, function(f) {
  x <- rd(f); if (!"policy_id" %in% names(x)) return(NULL)
  iso <- toupper(sub("_subsidy_records\\.csv$", "", basename(f)))
  x <- x[nzchar(x$policy_id), c("program", "policy_id"), drop = FALSE]
  if (!nrow(x)) return(NULL)
  t <- stats::aggregate(rep(1, nrow(x)) ~ program + policy_id, data = x, FUN = sum)
  t <- t[order(t$program, -t[[3]]), ]; t <- t[!duplicated(t$program), ]
  data.frame(country = iso, program = t$program, policy_id = t$policy_id, stringsAsFactors = FALSE)
}))
# Reviewed links from ledger programmes to IPS records, for ledgers whose rows carry no IPS id.
prog_map <- rd(file.path(ref, "ledger_programme_map.csv"))
bad_map <- setdiff(prog_map$policy_id, records$policy_id)
if (length(bad_map)) stop("ledger_programme_map.csv names unknown IPS records: ", paste(bad_map, collapse = ", "))
unused_map <- setdiff(seq_len(nrow(prog_map)), pr_match_programmes(fiscal2, prog_map))
if (length(unused_map)) warning("ledger_programme_map.csv rows matching no programme: ",
                                paste(prog_map$country[unused_map], prog_map$program_regex[unused_map], collapse = "; "))
attr_rows <- pr_attribute_funding(fiscal2, ledger_map, rd(file.path(ref, "us_tax_expenditure_map.csv")), unique(records$policy_id),
                                  prog_map, ips_techs)
funding <- pr_funding_by_policy(attr_rows, years = window)

fund_units <- unique(attr_rows[grepl("^(FUND|AGG)-", attr_rows$policy_id), c("policy_id", "program", "country", "source")])
fund_units <- fund_units[!duplicated(fund_units$policy_id), ]
fund_units <- data.frame(policy_id = fund_units$policy_id, policy_name = fund_units$program, iso = fund_units$country,
                         funding_source = fund_units$source,
                         origin = ifelse(startsWith(fund_units$policy_id, "AGG-"), "aggregate", "funding"), stringsAsFactors = FALSE)

# ---- Links ------------------------------------------------------------------------------------------------------
manual <- rd(file.path(ref, "policy_links_manual.csv"))
links <- rbind(
  data.frame(policy_id = links_ips$policy_id, target_id = links_ips$ips_id, relation = links_ips$relation,
             source = "IPS NIPO screen", note = paste(links_ips$n_entries, "NIPO entries"), stringsAsFactors = FALSE),
  if (nrow(manual)) data.frame(policy_id = manual$policy_id, target_id = manual$target_id, relation = manual$relation,
                               source = "manual", note = manual$note, stringsAsFactors = FALSE))
bad <- setdiff(c(links$policy_id, links$target_id), c(nipo_units$policy_id, ips_units$policy_id, fund_units$policy_id))
if (length(bad)) warning("Links to unknown policy ids: ", paste(bad, collapse = ", "))

cand <- pr_name_candidates(nipo_units[, c("policy_id", "policy_name", "iso")], fund_units[fund_units$origin == "funding", c("policy_id", "policy_name", "iso")])
cand$already_linked <- paste(cand$from_id, cand$to_id) %in% paste(links$policy_id, links$target_id)

# ---- Outputs ----------------------------------------------------------------------------------------------------
stmt <- pr_rollup(nipo_units, links, ips_units, funding)
fund_cols <- c("usd2024_window_exfossil", "usd2024_window_all", "usd2024_all_years")
add_fund <- function(x) { m <- match(x$policy_id, funding$policy_id); for (cc in fund_cols) x[[cc]] <- ifelse(is.na(m), 0, funding[[cc]][m]); x }
cols <- c("policy_id", "policy_name", "origin", "iso", "implementer", "package_id", "novelty", "first_announced", "status",
          "n_nipo_entries", "ips_cells", "ips_mean_score", "ips_max_score", "ips_lead_cells", fund_cols, "detail")
fill <- function(x) { for (cc in setdiff(cols, names(x))) x[[cc]] <- NA; x[, cols] }
reg <- rbind(
  fill(add_fund(transform(nipo_units, implementer = implementer, package_id = NA, first_announced = as.character(first_announced),
                          status = entry_statuses, n_nipo_entries = n_entries, detail = buckets))),
  fill(add_fund(transform(ips_units, implementer = iso, first_announced = announcement_date, status = ips_status,
                          n_nipo_entries = NA, detail = paste("IPS sets:", ips_sets)))),
  fill(add_fund(transform(fund_units, implementer = iso, package_id = NA, novelty = "Not assessed", detail = funding_source))))
reg$window <- paste(range(window), collapse = "-")

worklist <- links_ips[links_ips$relation != "same", , drop = FALSE]
worklist$nipo_policy <- nipo_units$policy_name[match(worklist$policy_id, nipo_units$policy_id)]
worklist$ips_name <- ips_units$policy_name[match(worklist$ips_id, ips_units$policy_id)]
worklist$action <- ifelse(worklist$relation == "part_of", "IPS record bundles several policies: consider splitting it",
                          "NIPO policy spans several IPS records: treat as a package, or merge the records")

# Reconciliation: the statement's basis is the window, in-scope, non-fossil rows of the advanced economies (G7, EU,
# Australia, Korea); the same split is given for every ledger country.
adv <- c("USA", "CAN", "GBR", "FRA", "DEU", "ITA", "JPN", "EU", "AUS", "KOR")
rw <- attr_rows[attr_rows$scope == "in" & attr_rows$year %in% window & !attr_rows$tech %in% c("Oil", "Gas", "Coal"), , drop = FALSE]
rw$group <- ifelse(rw$country %in% adv, "Advanced economies (G7, EU, AUS, KOR)", "Other G20-17 ledger countries")
rw_all <- rw; rw_all$group <- "All ledger countries"
recon <- stats::aggregate(usd2024 ~ group + attribution, data = rbind(rw, rw_all), FUN = sum)
recon$share_of_group <- recon$usd2024 / stats::ave(recon$usd2024, recon$group, FUN = sum)

entry_out <- data.frame(entry_id = u[["Entry ID"]], state_act_id = u[["State Act ID"]], implementer = u$impl, title = u[["Title"]],
                        announced = as.character(pr_as_date(u[["Announcement Date"]])), status = u$status, bucket = u$bucket,
                        in_statement_scope = u$in_statement_scope, grouping = paste(u$group_scope, u$group_raw, sep = " | "),
                        policy_name = u$policy_name, stringsAsFactors = FALSE)
entry_out$policy_id <- st$policy_id[match(entry_out$entry_id, st[["Entry ID"]])]
scr_ok <- screens[screens$decision != "excluded" & nzchar(screens$record_id), ]
entry_out$ips_record <- scr_ok$record_id[match(entry_out$entry_id, scr_ok$entry_id)]

wcsv(reg, "policy_register.csv"); wcsv(links, "policy_links.csv"); wcsv(stmt, "statement_policies.csv")
wcsv(entry_out, "nipo_entry_policy.csv"); wcsv(attr_rows, "funding_attribution.csv"); wcsv(recon, "funding_reconciliation.csv")
wcsv(cand, "link_candidates.csv"); wcsv(worklist, "ips_granularity_worklist.csv")

cat(sprintf("NIPO: %d entries in scope -> %d policies (%d new); IPS: %d records; funding units: %d (+%d aggregates)\n",
            nrow(st), nrow(nipo_units), sum(nipo_units$novelty == "New policy"), nrow(ips_units),
            sum(fund_units$origin == "funding"), sum(fund_units$origin == "aggregate")))
cat(sprintf("Links: %d IPS (%s), %d manual; NIPO policies with an IPS link: %d; with dollars: %d\n",
            nrow(links_ips), paste(names(table(links_ips$relation)), table(links_ips$relation), collapse = ", "),
            nrow(manual), sum(nzchar(stmt$ips_records)), sum(stmt$usd2024_window_exfossil > 0)))
ra <- recon[recon$group == "Advanced economies (G7, EU, AUS, KOR)", ]
cat(sprintf("Funding %s ex-fossil, advanced economies: USD %.1fbn; owned by IPS records %.1f%%; by NIPO-linked units %.1fbn\n",
            paste(range(window), collapse = "-"), sum(ra$usd2024) / 1e9,
            100 * sum(ra$share_of_group[!grepl("^funding programme|^aggregate", ra$attribution)]),
            sum(stmt$usd2024_window_exfossil[stmt$iso %in% c(adv, "MULTI")]) / 1e9))
cat("Wrote", out_dir, "\n")
