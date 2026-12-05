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

# Chart 09 of the trade-fence explainer: every US trade intervention in the 4 December 2026 policy snapshot mapped to
# the technologies and stages it reaches and to its stated objective (Security, Industrial competitiveness,
# Affordability & deployment, Other), next to the posture engine's choice for each cell. Reads the snapshot, the
# reviewed coverage and objectives tables (data/reference/trade_fence_explainer/) and the audit line table; writes
# data/09_*.csv and checks O1-O4. Run after 07_build_posture_lenses.R and before 02_draw_charts.R.

for (f in c("R/utils/supply_chain_stages.R", "R/strategic_position/trade_restrictiveness.R", "R/trade_fence_explainer/trade_overview.R",
            "R/trade_fence_explainer/explainer_charts.R", "R/trade_fence_explainer/intervention_objectives.R")) source(file.path(repo_root, f))
config <- getOption("opportunity_security.config")
cfg <- yaml::read_yaml(Sys.getenv("OPSI_TRADE_FENCE_EXPLAINER", file.path(repo_root, "config", "trade_fence_explainer.yml")))
oc <- cfg$objective_map
abs_path <- function(p) if (grepl("^([A-Za-z]:)?[/\\\\]", p)) p else file.path(repo_root, p)
data_out <- file.path(abs_path(cfg$output_dir), "data")
need <- function(p) { if (!file.exists(p)) stop(p, " not found."); p }
wcsv <- function(x, f) utils::write.csv(x, file.path(data_out, f), row.names = FALSE, na = "")
rdc <- function(p) utils::read.csv(need(abs_path(p)), stringsAsFactors = FALSE, check.names = FALSE, na.strings = c("", "NA"), encoding = "UTF-8")
qc <- list()
add_qc <- function(check, pass, detail) qc[[length(qc) + 1]] <<- data.frame(check = check, pass = isTRUE(pass), detail = detail)

snap <- rdc(cfg$policy_snapshot)
cov <- rdc(oc$coverage)
obj <- rdc(oc$objectives)
master <- utils::read.csv(file.path(repo_root, "data", "reference", "energy_hs6_master.csv"), colClasses = "character")
all_techs <- c("Batteries", "Coal", "Electric Grid", "Electric Vehicles", "Gas", "Geothermal", "Green Hydrogen", "Nuclear", "Oil", "Solar", "Wind")
techs <- unlist(cfg$techs)
basket <- tfe_producing_cells(tri_basket_cells(master, all_techs), techs)
lines <- readRDS(need(file.path(repo_root, config$processed_dir, "outputs", "us_trade_restrictiveness_goods.rds")))
lines <- as.data.frame(lines[lines$w > 0, c("hs6", "iso3", "w", "s232", "adcvd")])
lines$s232[is.na(lines$s232)] <- "none"
s338 <- rdc(oc$s338_check)
s338_hs6 <- unique(substr(gsub("[^0-9]", "", s338$code[toupper(as.character(s338$in_basket_hs6)) == "TRUE"]), 1, 6))

cl <- tfe_intervention_cells(snap, cov, basket, lines, s338_hs6, as.numeric(oc$min_import_share))
meta <- data.frame(entry_id = as.character(cov$entry_id), row_id = cov$row_id, short_label = cov$short_label, instrument = cov$instrument, policy = snap$policy[cov$row_id],
                   legal_authority = snap$legal_authority[cov$row_id], in_force = snap$in_force_2026_12_04[cov$row_id], stringsAsFactors = FALSE)
k <- match(meta$row_id, obj$row_id)
for (v in c("primary_objective", "objective_detail", "secondary_objective", "stated_objective_quote", "quote_source", "verification", "confidence"))
  meta[[v]] <- obj[[v]][k]
cells_txt <- tapply(paste(cl$tech, cl$stage, sep = " "), cl$entry_id, function(v) paste(unique(v), collapse = "; "))
meta$cells_reached <- unname(cells_txt[meta$entry_id])
meta$coverage_note <- cov$coverage_note
wcsv(meta, "09_intervention_objectives.csv")

mx <- tfe_objective_matrix(cl, meta, techs)
wcsv(mx, "09_objectives_by_technology.csv")

# by cell, with the posture engine's choice for the US
pp <- need(file.path(repo_root, config$processed_dir, cfg$posture_lenses$posture_table))
hdr <- names(utils::read.csv(pp, nrows = 1, check.names = FALSE))
P <- utils::read.csv(pp, colClasses = ifelse(hdr %in% c("iso3", "tech", "supply_chain", "strategic_choice"), NA, "NULL"), stringsAsFactors = FALSE)
P <- P[P$iso3 == "USA", ]
mm <- merge(cl, meta[c("entry_id", "instrument", "in_force", "primary_objective")], by = "entry_id")
mm <- mm[mm$in_force %in% "yes", ]
bc <- unique(basket[c("tech", "stage")])
bc$posture_choice <- P$strategic_choice[match(paste(bc$tech, bc$stage), paste(P$tech, P$supply_chain))]
for (o in TFE_OBJECTIVES) {
  key <- gsub("[^a-z]+", "_", tolower(o))
  bc[[paste0("n_", key)]] <- vapply(seq_len(nrow(bc)), function(i) length(unique(mm$instrument[mm$tech == bc$tech[i] & mm$stage == bc$stage[i] & mm$primary_objective == o])), integer(1))
  bc[[paste0("instruments_", key)]] <- vapply(seq_len(nrow(bc)), function(i) paste(unique(mm$instrument[mm$tech == bc$tech[i] & mm$stage == bc$stage[i] & mm$primary_objective == o]), collapse = "; "), character(1))
}
wcsv(bc[order(match(bc$tech, techs), match(bc$stage, c("Extraction", "Refining", "Components", "Assembly", "Recovery"))), ], "09_objectives_by_cell.csv")

# chart table: technology-specific instruments by objective, plus one row for economy-wide instruments (all goods, or
# all goods from one partner), which would otherwise repeat in every row
meta$scope <- ifelse(cov$coverage_rule[match(meta$entry_id, cov$entry_id)] %in% c("all", "partner"), "economy-wide", "technology-specific")
lab_of <- c(stats::setNames(unname(TFE_TECH_LABEL[techs]), techs))
tgt <- tfe_objective_matrix(cl[cl$entry_id %in% meta$entry_id[meta$scope == "technology-specific"], ], meta, techs)
tgt$row <- unname(lab_of[tgt$tech])
ew <- meta[meta$scope == "economy-wide" & meta$in_force %in% "yes", ]
ewm <- data.frame(tech = "All", objective = TFE_OBJECTIVES, n_instruments = vapply(TFE_OBJECTIVES, function(o) length(unique(ew$instrument[ew$primary_objective == o])), integer(1)),
                  instruments = vapply(TFE_OBJECTIVES, function(o) paste(unique(ew$instrument[ew$primary_objective == o]), collapse = "; "), character(1)),
                  stages = "", row = "All technologies (economy-wide)", stringsAsFactors = FALSE)
cm <- rbind(tgt, ewm)
# carve-outs that state a supply or deployment aim inside measures with another primary aim (reviewed table)
co <- if (!is.null(oc$carveouts)) rdc(oc$carveouts) else data.frame(tech = character(), text = character())
cm$carveouts <- vapply(seq_len(nrow(cm)), function(i) {
  if (cm$objective[i] != "Affordability & deployment") return("")
  paste((if ("chart_text" %in% names(co)) co$chart_text else co$text)[co$tech == cm$tech[i]], collapse = "; ")
}, character(1))
wcsv(cm, "09_chart_matrix.csv")
lab_choice <- c(secure = "Secure", preserve = "Preserve", catch_up = "Catch Up", partner = "Partner", accelerate = "Accelerate")
pt <- vapply(techs, function(t) {
  x <- P[P$tech == t & P$strategic_choice %in% names(lab_choice), ]
  if (!nrow(x)) return("Watch at every stage")
  parts <- vapply(names(lab_choice)[names(lab_choice) %in% x$strategic_choice], function(ch) {
    st <- x$supply_chain[x$strategic_choice == ch]
    st <- st[order(match(st, c("Extraction", "Refining", "Components", "Assembly", "Recovery", "Deployment")))]
    sprintf("%s: %s", lab_choice[[ch]], paste(tolower(st), collapse = ", "))
  }, character(1))
  paste(c(parts, "Watch elsewhere"), collapse = "; ")
}, character(1))
wcsv(data.frame(tech = techs, row = unname(lab_of[techs]), text = unname(pt)), "09_posture_text.csv")

# --- checks -------------------------------------------------------------------------------------------------------------
add_qc("O1. Every snapshot measure has a coverage rule and a stated objective", all(seq_len(nrow(snap)) %in% cov$row_id) && !anyDuplicated(cov$entry_id) && !anyNA(meta$primary_objective),
       sprintf("%d snapshot rows in %d coverage entries; %d entries with an objective; %d snapshot rows reach at least one basket cell", nrow(snap), nrow(cov), sum(!is.na(meta$primary_objective)),
               length(unique(cov$row_id[cov$entry_id %in% cl$entry_id]))))
add_qc("O2. Objectives use the four groups", all(meta$primary_objective %in% TFE_OBJECTIVES) && all(meta$secondary_objective %in% c(TFE_OBJECTIVES, "none") | is.na(meta$secondary_objective)),
       paste(sprintf("%s %d", names(table(meta$primary_objective)), as.integer(table(meta$primary_objective))), collapse = "; "))
inf <- meta$in_force %in% "yes"
add_qc("O3. Measures in force carry a quote checked against primary text", all(nzchar(meta$stated_objective_quote[inf]) & !is.na(meta$stated_objective_quote[inf])),
       sprintf("%d in force: %d read in primary text, %d secondary only, %d not found", sum(inf), sum(meta$verification[inf] %in% "primary text read"),
               sum(meta$verification[inf] %in% "secondary source only"), sum(meta$verification[inf] %in% "not found")))
add_qc("O4. Technology and cell tables agree", all(vapply(techs, function(t) {
  a <- sort(unique(unlist(strsplit(mx$instruments[mx$tech == t & nzchar(mx$instruments)], "; "))))
  b <- sort(unique(mm$instrument[mm$tech == t]))
  identical(a, b) }, logical(1))), sprintf("%d technology x objective cells; %d technology x stage cells", nrow(mx), nrow(bc)))
q_old <- utils::read.csv(file.path(data_out, "qc_checks.csv"), stringsAsFactors = FALSE)
q_old <- q_old[!grepl("^O[0-9]+\\.", q_old$check), ]
wcsv(rbind(q_old, do.call(rbind, qc)), "qc_checks.csv")
message(sprintf("Objective map: %d measures (%d in force); by objective (in force): %s; QC %d/%d pass.", nrow(meta), sum(inf),
                paste(sprintf("%s %d", names(table(meta$primary_objective[inf])), as.integer(table(meta$primary_objective[inf]))), collapse = ", "),
                sum(vapply(qc, function(x) isTRUE(x$pass), logical(1))), length(qc)))
