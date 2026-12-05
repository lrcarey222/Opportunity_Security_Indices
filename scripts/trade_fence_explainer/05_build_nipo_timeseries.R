source(local({
  resolve_bootstrap_path <- function() {
    candidate_starts <- character()
    fa <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
    if (length(fa) > 0) candidate_starts <- c(candidate_starts, dirname(sub("^--file=", "", fa[1])))
    candidate_starts <- unique(c(candidate_starts, getwd()))
    for (start in candidate_starts) {
      d <- normalizePath(start, winslash = "/", mustWork = FALSE)
      while (dirname(d) != d) {
        bootstrap <- file.path(d, "scripts", "utils", "bootstrap.R")
        if (file.exists(bootstrap)) return(bootstrap)
        d <- dirname(d)
      }
    }
    stop("Unable to resolve script path for bootstrap.")
  }
  resolve_bootstrap_path()
}))

# Chart 00e of the trade-fence explainer: distortive policy interventions announced worldwide since 2010 that name
# electro-industrial products, from the Global Trade Alert New Industrial Policy Observatory (NIPO) export. Writes
# data/00e_*.csv (aggregates only; the entry-level list goes to data/processed, which is not published) and appends
# quality checks N1-N10 to data/qc_checks.csv. Run after 03_build_trade_overview.R and before 02_draw_charts.R.
# Rules: R/trade_fence_explainer/nipo_timeseries.R; settings: `nipo` in the explainer config.

for (f in c("R/utils/supply_chain_stages.R", "R/strategic_position/trade_restrictiveness.R",
            "R/trade_fence_explainer/trade_overview.R", "R/trade_fence_explainer/nipo_timeseries.R")) source(file.path(repo_root, f))
config <- getOption("opportunity_security.config")
cfg <- yaml::read_yaml(Sys.getenv("OPSI_TRADE_FENCE_EXPLAINER", file.path(repo_root, "config", "trade_fence_explainer.yml")))
nc <- cfg$nipo
for (k in c("as_of", "first_year", "last_full_year", "provisional_from", "max_hs_codes", "focused_share", "include_list")) {
  if (is.null(nc[[k]])) stop("config nipo.", k, " is missing.")
}
abs_path <- function(p) if (grepl("^([A-Za-z]:)?[/\\\\]", p)) p else file.path(repo_root, p)
data_out <- file.path(abs_path(cfg$output_dir), "data")
wcsv <- function(x, f, dir = data_out) utils::write.csv(x, file.path(dir, f), row.names = FALSE, na = "")
read_nipo <- function(p) {
  p <- abs_path(p)
  if (!file.exists(p)) stop(p, " not found.")
  readxl::read_excel(p, sheet = 1, guess_max = 100000)
}
qc <- list()
add_qc <- function(check, pass, detail) qc[[length(qc) + 1]] <<- data.frame(check = check, pass = isTRUE(pass), detail = detail)

# --- basket and rules -----------------------------------------------------------------------------------------------
master <- utils::read.csv(file.path(repo_root, "data", "reference", "energy_hs6_master.csv"), colClasses = "character")
all_techs <- c("Batteries", "Coal", "Electric Grid", "Electric Vehicles", "Gas", "Geothermal", "Green Hydrogen", "Nuclear", "Oil", "Solar", "Wind")
basket0 <- unique(tfe_producing_cells(tri_basket_cells(master, all_techs), unlist(cfg$techs))[c("tech", "hs6")])
basket <- tfe_nipo_basket(basket0, if (is.null(nc$hs2022_successors)) list() else nc$hs2022_successors)
inc <- utils::read.csv(abs_path(nc$include_list), colClasses = "character")
eu <- unlist(nc$eu_members)
as_of <- as.Date(nc$as_of)
first_year <- as.integer(nc$first_year); last_full <- as.integer(nc$last_full_year); prov_from <- as.integer(nc$provisional_from)
cur_year <- as.integer(format(as_of, "%Y"))
years <- seq(first_year, last_full)
max_codes <- as.integer(nc$max_hs_codes)
rules <- if (is.null(nc$exclusions)) list() else nc$exclusions

build <- function(raw, rules_used = rules, include_ids = inc$entry_id, max_c = max_codes, levels = unlist(nc$exclude_levels), ifi = nc$ifi_title) {
  e <- tfe_nipo_entries(raw, eu)
  e <- tfe_nipo_scope(e, basket, TFE_CLEAN_TECHS)
  e <- tfe_nipo_classify(e, nc$assessment, max_c, levels, first_year, cur_year, ifi, rules_used, include_ids)
  # techs of reviewed include-list entries come from the list (their HS codes miss the basket)
  m <- match(e$entry_id, inc$entry_id)
  fill <- e$included_by_review & !is.na(m) & !nzchar(e$techs)
  e$techs[fill] <- inc$techs[m[fill]]
  e$touches_clean[fill] <- vapply(strsplit(inc$techs[m[fill]], "; ", fixed = TRUE), function(t) any(t %in% TFE_CLEAN_TECHS), logical(1))
  e$jurisdiction_group <- tfe_nipo_jurisdiction_group(e, eu)
  e
}

# --- current extract ------------------------------------------------------------------------------------------------
raw <- read_nipo(nc$extract)
e <- build(raw)
s <- e[e$in_scope & e$year %in% years, ]
fam <- tfe_nipo_counts(s, "family", years, TFE_NIPO_FAMILIES)
jur_levels <- c("China", "United States", "European Union", "India", "Other economies")
jur <- tfe_nipo_counts(s, "jurisdiction_group", years, jur_levels)
tot <- tfe_nipo_counts(s, NULL, years)
fam$provisional <- fam$year >= prov_from
jur$provisional <- jur$year >= prov_from
wcsv(fam, "00e_distortive_policies_by_family.csv")
wcsv(jur, "00e_distortive_policies_by_jurisdiction.csv")
tl <- strsplit(s$techs, "; ", fixed = TRUE)
st <- data.frame(year = rep(s$year, lengths(tl)), tech = unlist(tl))
wcsv(tfe_nipo_counts(st, "tech", years, unlist(cfg$techs)), "00e_distortive_policies_by_technology.csv")

# sensitivity: the same yearly count under other rules (each re-classifies the same entries)
cnt <- function(keep, ee = e) vapply(years, function(y) sum(keep & ee$year == y, na.rm = TRUE), integer(1))
alt <- function(...) build(raw, ...)
e_nosig <- alt(rules_used = list(), include_ids = character())
e_nolisted <- alt(rules_used = Filter(function(r) r$id != "china_listed_company", rules))
e_wide <- alt(max_c = .Machine$integer.max)
e_ifi <- alt(levels = character(), ifi = NULL)
impl_year <- as.integer(format(e$implemented, "%Y"))
ok_but_year <- e$out_reason %in% c("", "outside the year window")   # passes every rule except the announcement window
dist <- e$assessment == nc$assessment
sens <- data.frame(
  year = years,
  main = cnt(e$in_scope),
  focused = cnt(e$in_scope & (e$basket_share >= as.numeric(nc$focused_share) | e$included_by_review)),
  state_acts = vapply(years, function(y) length(unique(e$state_act_id[e$in_scope & e$year == y])), integer(1)),
  clean_energy_and_grid = cnt(e$in_scope & e$touches_clean),
  fuels_only = cnt(e$in_scope & !e$touches_clean),
  excluding_sanctions = cnt(e$in_scope & !e$sanction),
  with_china_listed_company_rows = cnt(e_nolisted$in_scope, e_nolisted),
  first_draft_rule_no_signature_exclusions = cnt(e_nosig$in_scope, e_nosig),
  with_economy_wide = cnt(e_wide$in_scope, e_wide),
  with_international_financial_institutions = cnt(e_ifi$in_scope, e_ifi),
  by_implementation_year = vapply(years, function(y) sum(ok_but_year & impl_year == y, na.rm = TRUE), integer(1)),
  liberalising_same_scope = cnt(e$assessment == "Liberalising" & !e$is_ifi & e$n_basket_hs6 > 0 & e$n_hs6 <= max_codes & !nzchar(e$signature)),
  all_distortive_any_product = cnt(dist),
  provisional = years >= prov_from)
wcsv(sens, "00e_distortive_policies_sensitivity.csv")

# like-for-like window for the partial current year (1 January to the as-of month and day, every year)
win_years <- seq(first_year, cur_year)
sw <- data.frame(year = win_years, window = sprintf("1 January - %s", trimws(format(as_of, "%e %B"))),
                 main = tfe_nipo_same_window(e[e$in_scope, ], win_years, as_of),
                 focused = tfe_nipo_same_window(e[e$in_scope & (e$basket_share >= as.numeric(nc$focused_share) | e$included_by_review), ], win_years, as_of))
wcsv(sw, "00e_same_window_comparison.csv")

# what the rules removed (2010 to the last full year): one row per reason
ew <- e[dist & !is.na(e$year) & e$year %in% years, ]
lab <- stats::setNames(vapply(rules, function(r) r$label, character(1)), paste0("excluded: ", vapply(rules, function(r) r$id, character(1))))
exs <- as.data.frame(table(reason = ifelse(ew$in_scope, "in scope", ew$out_reason)), stringsAsFactors = FALSE)
exs$label <- ifelse(exs$reason %in% names(lab), unname(lab[exs$reason]), "")
exs$included_by_review <- ifelse(exs$reason == "in scope", sum(ew$included_by_review), NA)
wcsv(exs[order(-exs$Freq), ], "00e_distortive_policies_scope_summary.csv")

# entry-level list for traceability (not published: titles are licensed GTA content)
ent <- s[order(s$announced, s$entry_id), c("entry_id", "state_act_id", "announced", "year", "jurisdiction_group", "level", "gta_type", "family",
                                           "sanction", "techs", "n_hs6", "n_basket_hs6", "basket_share", "included_by_review", "title")]
ent_path <- file.path(repo_root, config$processed_dir, nc$entries_out)
dir.create(dirname(ent_path), recursive = TRUE, showWarnings = FALSE)
utils::write.csv(ent, ent_path, row.names = FALSE, na = "")
stale <- file.path(data_out, "00e_distortive_policies_entries.csv")
if (file.exists(stale)) invisible(file.remove(stale))

wcsv(data.frame(item = c("basket_hs6_codes", "in_scope_entries", "firm_specific_share", "first_year", "last_full_year", "provisional_from", "as_of"),
                value = c(length(unique(basket0$hs6)), nrow(s), round(mean(s$policy_level %in% "Firm-specific"), 3), first_year, last_full, prov_from, nc$as_of)),
     "00e_meta.csv")

# --- revisions between extracts ---------------------------------------------------------------------------------------
lag_years <- seq(last_full - 3, cur_year)
lag <- data.frame(vintage = nc$label, year = lag_years, n = vapply(lag_years, function(y) sum(e$in_scope & e$year == y, na.rm = TRUE), integer(1)))
for (v in nc$vintages) {
  vp <- abs_path(v$file)
  if (!file.exists(vp)) { warning(vp, " not found; revisions row skipped."); next }
  ve <- build(read_nipo(vp))
  lag <- rbind(lag, data.frame(vintage = v$label, year = lag_years, n = vapply(lag_years, function(y) sum(ve$in_scope & ve$year == y, na.rm = TRUE), integer(1))))
}
wcsv(lag, "00e_reporting_lag.csv")

# --- quality checks ---------------------------------------------------------------------------------------------------
ids <- as.character(raw[["Entry ID"]])
per <- function(col) sum(tapply(as.character(raw[[col]]), ids, function(v) length(unique(v)) > 1))
inc_n <- vapply(c("Initial Assessment (Change Relative to 1 Jan 2009)", "Announcement Date", "GTA Intervention Type", "Product: HS 6-digit (2022)"), per, integer(1))
add_qc("N1. NIPO rows collapse to one row per intervention", nrow(e) == length(unique(ids)) && all(inc_n == 0),
       sprintf("%d export rows -> %d interventions (EU-level measures repeat under each member state); interventions with conflicting assessment / date / type / HS list across rows: %s",
               nrow(raw), nrow(e), paste(inc_n, collapse = " / ")))
fl <- vapply(names(TFE_NIPO_FLAG_FAMILY), function(k) tfe_nipo_bool(raw[[k]][!duplicated(ids)]), logical(nrow(e)))
add_qc("N2. Each intervention has one instrument family", all(rowSums(fl) <= 1) && !anyNA(e$family) && all(e$family %in% TFE_NIPO_FAMILIES),
       sprintf("GTA policy flags set per intervention: %s; %d with no flag go to 'Sanctions and other'; sanctions overlay %d",
               paste(sprintf("%s: %d", names(table(rowSums(fl))), as.integer(table(rowSums(fl)))), collapse = ", "), sum(rowSums(fl) == 0), sum(e$sanction)))
rec <- all(tapply(fam$n, fam$year, sum) == tot$n) && all(tapply(jur$n, jur$year, sum) == tot$n) && all(sens$main == tot$n)
add_qc("N3. Chart 00e totals reconcile", rec,
       sprintf("Family and jurisdiction stacks sum to the in-scope total every year (%d interventions %d-%d)", sum(tot$n), min(years), max(years)))
named <- unique(unlist(tfe_nipo_codes(e$hs6)))
miss <- setdiff(unique(basket0$hs6), named)
miss_unmapped <- setdiff(miss, names(nc$hs2022_successors))
add_qc("N4. Basket codes match NIPO's HS 2022 product lists", length(miss_unmapped) == 0,
       sprintf("%d of %d basket HS6 codes are named by at least one NIPO intervention; not named: %s%s", length(unique(basket0$hs6)) - length(miss),
               length(unique(basket0$hs6)), if (length(miss)) paste(miss, collapse = " ") else "none",
               if (length(miss)) sprintf(" (HS 2017 codes matched through their HS 2022 successors: %s)", paste(intersect(miss, names(nc$hs2022_successors)), collapse = " ")) else ""))
n_ew <- sum(ew$out_reason == sprintf("economy-wide (over %d HS6 codes)", max_codes))
n_ifi <- sum(ew$out_reason == "international financial institution" & ew$n_basket_hs6 > 0 & ew$n_hs6 <= max_codes)
add_qc("N5. Economy-wide and multilateral-bank interventions counted apart",
       !any(s$n_hs6 > max_codes & !s$included_by_review) && !any(s$is_ifi),
       sprintf("%d distortive interventions %d-%d name over %d HS6 codes incl. electro-industrial ones (%d sanctions) and %d multilateral-bank entries would otherwise be in scope; both are excluded and shown in the sensitivity file",
               n_ew, min(years), max(years), max_codes, sum(ew$sanction & ew$out_reason == sprintf("economy-wide (over %d HS6 codes)", max_codes)), n_ifi))
add_qc("N6. Partial year compared like for like, not drawn", max(fam$year) == last_full && cur_year > last_full && max(e$announced[e$in_scope], na.rm = TRUE) <= as_of,
       sprintf("Bars run to %d (%d onwards provisional); %d is compared over %s: %d vs %d in %d (latest in-scope announcement %s)",
               last_full, prov_from, cur_year, sw$window[1], sw$main[sw$year == cur_year], sw$main[sw$year == cur_year - 1], cur_year - 1,
               format(max(e$announced[e$in_scope], na.rm = TRUE))))
if (length(nc$vintages) && nrow(lag) > length(lag_years)) {
  first_v <- nc$vintages[[1]]$label
  g <- function(v, y) lag$n[lag$vintage == v & lag$year == y]
  rev_prov <- g(nc$label, prov_from) - g(first_v, prov_from)
  add_qc("N7. Provisional years are still being revised", rev_prov != 0 || prov_from > last_full,
         paste(vapply(c(prov_from - 1, prov_from), function(y) sprintf("%d: %d in the %s extract, %d in the %s (%+.0f%%)", y, g(first_v, y), first_v,
                                                                      g(nc$label, y), nc$label, 100 * (g(nc$label, y) / g(first_v, y) - 1)), character(1)), collapse = "; "))
} else add_qc("N7. Provisional years are still being revised", FALSE, "No earlier extract found")
add_qc("N8. Sanctions form their own family", all(s$family[s$sanction] == "Sanctions and other"),
       sprintf("Sanctions in scope: %d of %d in 2022; %d of %d over %d-%d", sum(s$sanction & s$year == 2022), sum(s$year == 2022),
               sum(s$sanction), nrow(s), min(years), max(years)))
hit <- vapply(rules, function(r) sum(e$signature == r$id & dist & e$year %in% years & e$n_basket_hs6 > 0, na.rm = TRUE), integer(1))
add_qc("N9. Every misfit signature still matches this extract", all(hit > 0),
       paste(sprintf("%s %d", vapply(rules, function(r) r$id, character(1)), hit), collapse = "; "))
iv <- e[e$entry_id %in% inc$entry_id, ]
add_qc("N10. Reviewed include-list entries found and in scope", nrow(iv) == nrow(inc) && all(iv$in_scope),
       sprintf("%d of %d listed entries found; %d in scope (%s)", nrow(iv), nrow(inc), sum(iv$in_scope),
               paste(sprintf("%s:%s", iv$entry_id, ifelse(iv$in_scope, "in", iv$out_reason)), collapse = ", ")))
q_old <- utils::read.csv(file.path(data_out, "qc_checks.csv"), stringsAsFactors = FALSE)
q_old <- q_old[!grepl("^N[0-9]+\\.", q_old$check), ]
wcsv(rbind(q_old, do.call(rbind, qc)), "qc_checks.csv")
message(sprintf("NIPO: %d in-scope distortive interventions %d-%d; by year %s; QC %d/%d pass.", sum(tot$n), min(years), max(years),
                paste(sprintf("%d:%d", tot$year, tot$n), collapse = " "), sum(vapply(qc, function(x) isTRUE(x$pass), logical(1))), length(qc)))
