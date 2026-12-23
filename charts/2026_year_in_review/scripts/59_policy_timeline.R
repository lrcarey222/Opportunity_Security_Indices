# Chart family 5: 5H the year's electro-industrial policy moments on the running count of distortive measures
# announced in 2026, with 2025 for comparison (both from the same GTA NIPO extract). Scope: the trade-fence explainer's
# chart 00e rules (config/trade_fence_explainer.yml `nipo`, R/trade_fence_explainer/nipo_timeseries.R). Moments:
# data/raw/05_industrial_policy/manual/policy_moments_2026.csv (hand-picked; each is checked against GTA's state act).
# Inputs: the newest "GTA NIPO - <Month> <Year>.xlsx" in OPSI_RAW_DIR (default <repo>/data/raw), or YIR_NIPO_XLSX.
# Writes aggregates only (daily counts and the moments table); GTA titles are licensed and are not written.
# Usage: Rscript scripts/59_policy_timeline.R
source(file.path(dirname(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])), "lib_render.R"))
for (f in c("R/utils/supply_chain_stages.R", "R/strategic_position/trade_restrictiveness.R",
            "R/trade_fence_explainer/trade_overview.R", "R/trade_fence_explainer/nipo_timeseries.R")) source(file.path(REPO_ROOT, f))
source(yir_path("R", "policy_timeline.R"))
FAMD <- "05_industrial_policy"
YEAR <- 2026L; REF_YEAR <- 2025L

# --- the extract -----------------------------------------------------------------------------------------------------
raw_dir <- Sys.getenv("OPSI_RAW_DIR", file.path(REPO_ROOT, "data", "raw"))
cand <- list.files(raw_dir, pattern = "^GTA NIPO - [A-Za-z]+ [0-9]{4}\\.xlsx$", full.names = TRUE)
vint <- as.Date(paste("1", sub("^GTA NIPO - ([A-Za-z]+ [0-9]{4})\\.xlsx$", "\\1", basename(cand))), "%d %B %Y")
nipo_path <- Sys.getenv("YIR_NIPO_XLSX", "")
if (!nzchar(nipo_path)) {
  if (!length(cand)) stop("No 'GTA NIPO - <Month> <Year>.xlsx' in ", raw_dir, "; set OPSI_RAW_DIR or YIR_NIPO_XLSX.")
  nipo_path <- cand[which.max(vint)]
}
# The first extract of the current year shows how much the reference year has grown since (late entries).
early_path <- if (any(vint >= as.Date(sprintf("%d-01-01", YEAR)))) cand[vint >= as.Date(sprintf("%d-01-01", YEAR))][which.min(vint[vint >= as.Date(sprintf("%d-01-01", YEAR))])] else NA_character_
extract <- sub("^GTA NIPO - (.*)\\.xlsx$", "\\1", basename(nipo_path))
message("NIPO extract: ", nipo_path)
raw <- readxl::read_excel(nipo_path, sheet = 1, guess_max = 100000)

# --- scope: the chart 00e rules ------------------------------------------------------------------------------------------
cfg <- yaml::read_yaml(file.path(REPO_ROOT, "config", "trade_fence_explainer.yml")); nc <- cfg$nipo
master <- utils::read.csv(file.path(REPO_ROOT, "data", "reference", "energy_hs6_master.csv"), colClasses = "character")
all_techs <- c("Batteries", "Coal", "Electric Grid", "Electric Vehicles", "Gas", "Geothermal", "Green Hydrogen", "Nuclear", "Oil", "Solar", "Wind")
basket0 <- unique(tfe_producing_cells(tri_basket_cells(master, all_techs), unlist(cfg$techs))[c("tech", "hs6")])
basket <- tfe_nipo_basket(basket0, if (is.null(nc$hs2022_successors)) list() else nc$hs2022_successors)
inc <- utils::read.csv(file.path(REPO_ROOT, nc$include_list), colClasses = "character")
eu <- unlist(nc$eu_members)
build <- function(r) {
  x <- tfe_nipo_entries(r, eu)
  x <- tfe_nipo_scope(x, basket, TFE_CLEAN_TECHS)
  x <- tfe_nipo_classify(x, nc$assessment, as.integer(nc$max_hs_codes), unlist(nc$exclude_levels), as.integer(nc$first_year), YEAR,
                         nc$ifi_title, if (is.null(nc$exclusions)) list() else nc$exclusions, inc$entry_id)
  x$jurisdiction_group <- tfe_nipo_jurisdiction_group(x, eu)
  x
}
e <- build(raw)
as_of <- max(e$announced[!is.na(e$announced) & e$announced <= Sys.Date()])
s <- e[which(e$in_scope & e$year %in% c(REF_YEAR, YEAR)), ]

# --- series, moments, checks -----------------------------------------------------------------------------------------------
cum <- pt_daily_cumulative(s, c(REF_YEAR, YEAR), as_of)
mom <- utils::read.csv(yir_raw(FAMD, "manual", "policy_moments_2026.csv"), stringsAsFactors = FALSE, colClasses = c(state_act_id = "character"))
mom <- pt_moments(mom, s, cum, YEAR)
n_cur <- sum(s$year == YEAR); n_ref <- sum(s$year == REF_YEAR)
same <- function(df) sum(format(df$announced, "%m-%d") <= format(as_of, "%m-%d"))
n_ref_same <- same(s[s$year == REF_YEAR, ])
ind <- s$jurisdiction_group == "India"
n_cur_xind <- sum(s$year == YEAR & !ind); n_ref_same_xind <- same(s[s$year == REF_YEAR & !ind, ])
ind_loc <- c(sum(ind & s$year == REF_YEAR & s$family == "Localisation, procurement and FDI rules"),
             sum(ind & s$year == YEAR & s$family == "Localisation, procurement and FDI rules"))
message(sprintf("5H: %s extract to %s; %d in-scope measures announced in %d, %d in %d (%d by %s); excluding India %d vs %d; India local-content %d -> %d",
                extract, as_of, n_cur, YEAR, n_ref, REF_YEAR, n_ref_same, format(as_of, "%d %b"), n_cur_xind, n_ref_same_xind, ind_loc[1], ind_loc[2]))
n_ref_early <- NA_integer_; early_label <- NA_character_
if (!is.na(early_path) && normalizePath(early_path) != normalizePath(nipo_path)) {
  ee <- build(readxl::read_excel(early_path, sheet = 1, guess_max = 100000))
  n_ref_early <- sum(ee$in_scope & ee$year == REF_YEAR, na.rm = TRUE)
  early_label <- sub("^GTA NIPO - (.*)\\.xlsx$", "\\1", basename(early_path))
  message(sprintf("5H: %d in the %s extract: %d, now %d", REF_YEAR, early_label, n_ref_early, n_ref))
}
by_grp <- as.data.frame.matrix(table(s$jurisdiction_group, s$year))
by_fam <- as.data.frame.matrix(table(s$family, s$year))
utils::write.csv(cum, yir_processed(FAMD, "policy_timeline_daily.csv"), row.names = FALSE)
utils::write.csv(mom[, c("n", "state_act_id", "announced", "actor", "label", "class", "families", "n_interventions", "cum")],
                 yir_processed(FAMD, "policy_timeline_moments.csv"), row.names = FALSE)
utils::write.csv(data.frame(group = c(rownames(by_grp), rownames(by_fam)), kind = rep(c("government", "instrument"), c(nrow(by_grp), nrow(by_fam))),
                            rbind(by_grp, by_fam), check.names = FALSE), yir_processed(FAMD, "policy_timeline_breakdown.csv"), row.names = FALSE)

# --- chart ----------------------------------------------------------------------------------------------------------------
hz <- utils::read.csv(yir_path("data", "raw", "01_hormuz", "manual", "hormuz_events.csv"), stringsAsFactors = FALSE)
events <- data.frame(date = as.Date(hz$date[hz$label == "War begins"]), label = "Hormuz\ncrisis")
ahead <- n_cur > n_ref_same && n_cur_xind > n_ref_same_xind
TITLE <- sprintf("Electro-industrial policy in %d: %s new industrial policy measures by mid-December, %s %d's pace", YEAR,
                 format(n_cur, big.mark = ","), if (ahead) "ahead of" else "not clearly ahead of", REF_YEAR)
SUB <- sprintf(paste("Running total of interventions announced in %d that Global Trade Alert assesses as distortive and that name",
                     "electro-industrial products, against %d (%s by the same date). Numbered: twelve of the year's biggest moments."), YEAR, REF_YEAR,
               format(n_ref_same, big.mark = ","))
NOTES <- c(
  paste(sprintf(paste("Note: One count per GTA intervention, not weighted by trade or money; same scope rules as the trade-fence explainer",
                      "(chart 00e): electro-industrial HS6 codes named, economy-wide lists and multilateral banks excluded. Both years come",
                      "from the %s extract; %d will rise as GTA records late entries"), extract, YEAR),
        if (is.na(n_ref_early)) "." else sprintf("(%d grew from %s in the %s extract to %s).", REF_YEAR, format(n_ref_early, big.mark = ","),
                                                 early_label, format(n_ref, big.mark = ","))),
  sprintf(paste("India accounts for much of the rise: GTA now records Indian local-content tenders (%d in %d, %d in %d). Excluding India,",
                "%d is %s%% above %d over the same 1 Jan-%s window."), ind_loc[1], REF_YEAR, ind_loc[2], YEAR, YEAR,
          sprintf("%+.0f", 100 * (n_cur_xind / n_ref_same_xind - 1)), REF_YEAR, trimws(format(as_of, "%e %b"))),
  "Moments chosen by NEIS among national and EU-level measures; dates are GTA announcement dates. Marker colour follows GTA's instrument flags.")
SRC <- sprintf("Source: Global Trade Alert, New Industrial Policy Observatory (%s extract, entries to %s); NEIS analysis.",
               extract, trimws(format(as_of, "%e %B %Y")))
rend <- function(id, ...) if (!nzchar(Sys.getenv("POL_ONLY")) || grepl(Sys.getenv("POL_ONLY"), id)) yir_render(id, ...)
rend("05H_policy_moments_timeline", FAMD, function() {
  m <- pt_marker_lanes(mom, lift = 120, step = 135)
  yir_panels(list(list(plot = pt_chart_timeline(cum, m, events, YEAR, REF_YEAR, as_of, family = FAM), h = 3.3),
                  list(plot = pt_chart_key(m, family = FAM), h = 2.35)))
}, body_h = 5.65, title = TITLE, subtitle = SUB, notes = NOTES, source = SRC,
data = merge(cum[, c("year", "date", "cum")], transform(mom[, c("date", "n", "actor", "label", "class")], year = YEAR), by = c("year", "date"), all.x = TRUE),
meta = list(coverage = sprintf("Worldwide; %d and %d to %s", REF_YEAR, YEAR, format(as_of)), vintage = paste("GTA NIPO", extract),
            caveats = c("Counts, not trade- or money-weighted.", "Recent weeks are incomplete until GTA back-fills.",
                        "India's 2026 count is inflated by newly tracked local-content tenders."),
            data_quality = "medium: counts are robust to the scope rules but sensitive to GTA's coverage drives", originality = "medium-high"))
