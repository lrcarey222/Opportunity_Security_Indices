# Industrial Capability Space diagnostics, Output L (auto spillovers), tests A1 and A2: do auto inventors and auto
# firms move into batteries, grid storage, robotics or defense more often than those of seven comparison fields?
# Runs the frozen plan docs/capability_space/AUTO_SPILLOVER_TEST_PLAN.md. Definitions the plan leaves open are listed
# at the top of R/capability_space/cs_spillover_carryover.R; they were fixed before any result was computed.
#
# Usage (from the repo root):
#   Rscript scripts/capability_space/diag_spillover_carryover.R [--steps=pairs,inventors,firms,a1,a2,read]
#           [--tmp=<scratch dir>] [--force] [--memory=3GB] [--min-free-gb=10]
#
# Reads the Parquet panels of build_patent_panels.R. Steps pairs/inventors/firms write intermediate Parquet files to
# --tmp and are skipped when the file exists; a1 and a2 each write their CSVs; read applies the reading rules.
#
# Outputs: outputs/capability_space/diagnostics/L_auto_spillovers/
#   L1_inventor_transition_rates.csv, L1_inventor_ratios.csv, L1_movers_same_or_new_firm.csv, L1_control_coverage.csv
#   L2_firm_entry_rates.csv, L2_firm_entry_models.csv, L12_carryover_reading.csv

args <- commandArgs(trailingOnly = TRUE)
arg <- function(name, default) sub(paste0("^--", name, "="), "", c(grep(paste0("^--", name, "="), args, value = TRUE), paste0("--", name, "=", default))[1])
ALL_STEPS <- c("pairs", "inventors", "firms", "a1", "a2", "read")
steps <- strsplit(arg("steps", paste(ALL_STEPS, collapse = ",")), ",")[[1]]
if (length(bad <- setdiff(steps, ALL_STEPS))) stop("Unknown step: ", paste(bad, collapse = ", "))
force <- "--force" %in% args
min_free <- as.numeric(arg("min-free-gb", "10"))

root <- local({
  fa <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  start <- if (length(fa)) dirname(normalizePath(sub("^--file=", "", fa[1]), mustWork = FALSE)) else getwd()
  d <- normalizePath(start, winslash = "/", mustWork = FALSE)
  while (dirname(d) != d && !file.exists(file.path(d, "scripts", "utils", "capability_space_io.R"))) d <- dirname(d)
  d
})
source(file.path(root, "scripts", "utils", "capability_space_io.R"))
cfg <- cs_config(cs_find_root(root))
for (f in c("cs_patent_fields.R", "cs_spillover_carryover.R")) source(file.path(cfg$root, "R", "capability_space", f))
suppressPackageStartupMessages(library(data.table))
setDTthreads(1); fixest::setFixest_nthreads(1)  # four threads crashed R (segmentation fault) on Windows

panel_dir <- cs_path(cfg, "normalized", "uspto_patentsview", "panels")
L_DIR <- cs_path(cfg, "diagnostics", "L_auto_spillovers")
tmp <- normalizePath(arg("tmp", file.path(tempdir(), "carryover")), winslash = "/", mustWork = FALSE)
for (d in c(L_DIR, tmp, file.path(tmp, "duck"))) dir.create(d, recursive = TRUE, showWarnings = FALSE)
t0 <- Sys.time()
say <- function(...) message(sprintf("[diag_spillover_carryover %.1f min] ", as.numeric(difftime(Sys.time(), t0, units = "mins"))), ...)
write_l <- function(df, name) { utils::write.csv(df, file.path(L_DIR, name), row.names = FALSE, na = ""); say("wrote ", name, " (", nrow(df), " rows)") }
mid <- function(x) file.path(tmp, paste0(x, ".parquet"))

con <- DBI::dbConnect(duckdb::duckdb())
sql <- function(...) invisible(DBI::dbExecute(con, paste0(...)))
ask <- function(...) as.data.table(DBI::dbGetQuery(con, paste0(...)))
q <- function(p) paste0("'", gsub("'", "''", p, fixed = TRUE), "'")
sql("SET memory_limit='", arg("memory", "3GB"), "'")
sql("SET threads=4"); sql("SET preserve_insertion_order=false")
sql("SET temp_directory=", q(file.path(tmp, "duck")))
for (x in c("patents", "inventors", "firms")) {
  f <- file.path(panel_dir, paste0(x, ".parquet"))
  if (!file.exists(f)) stop("Missing ", basename(f), "; run scripts/capability_space/build_patent_panels.R first.")
  sql("CREATE VIEW ", x, " AS SELECT * FROM read_parquet(", q(f), ")")
}
check_disk <- function(need_gb = 0) {
  o <- tryCatch(system2("df", c("-Pk", shQuote(tmp)), stdout = TRUE), error = function(e) character())
  if (length(o) < 2) stop("Cannot read free disk space (df not found); run from a shell that has it.")
  free <- as.numeric(strsplit(trimws(sub("^.*?\\s([0-9]+\\s+[0-9]+\\s+[0-9]+\\s+[0-9]+%).*$", "\\1", o[2], perl = TRUE)), "\\s+")[[1]][3]) / 1024^2
  if (is.na(free) || free - need_gb < min_free) stop(sprintf("Free disk %.1f GB; the step needs %.1f GB and %.0f GB must stay free.", free, need_gb, min_free))
  say(sprintf("free disk %.1f GB", free))
}
copy_to <- function(query, name, need_gb = 2) {
  dest <- mid(name)
  if (file.exists(dest) && !force) { say(name, ": exists, skipped"); return(invisible()) }
  check_disk(need_gb)
  part <- paste0(dest, ".part"); unlink(part)
  n <- sql("COPY (", query, ") TO ", q(part), " (FORMAT parquet, COMPRESSION zstd)")
  if (file.exists(dest)) unlink(dest)
  if (!file.rename(part, dest)) stop("Cannot rename ", basename(part))
  say(sprintf("%s: %s rows, %.0f MB", name, format(n, big.mark = ","), file.size(dest) / 1024^2))
}
pq <- function(name) { if (!file.exists(mid(name))) stop("Missing ", name, "; run the earlier step."); paste0("read_parquet(", q(mid(name)), ")") }

# Model results are saved per target and version, keyed by the code that made them, so an interrupted run resumes.
code_key <- substr(digest::digest(lapply(file.path(cfg$root, c("R/capability_space/cs_spillover_carryover.R", "scripts/capability_space/diag_spillover_carryover.R")), readLines), "sha256"), 1, 10)
saved <- function(test, tg, v) file.path(tmp, sprintf("%s_%s_%s_%s.rds", test, tg, v, code_key))
W <- as.data.table(cs_sc_windows())
ALL_T <- c(CS_SC_TARGETS, CS_SC_UNRELATED)
role_of <- function(t) ifelse(t %in% CS_SC_TARGETS, "target", "unrelated_check")

# --- 1. Tables ------------------------------------------------------------------------------------------------------
if ("pairs" %in% steps) {
  copy_to(cs_sc_sql_inventor_ids("inventors", "patents"), "inventor_ids")
  copy_to(cs_sc_sql_ip("inventors", "patents", pq("inventor_ids")), "ip", 4)
}
if ("inventors" %in% steps) {
  copy_to(cs_sc_sql_inventor_windows(pq("ip")), "inventor_windows", 3)
  copy_to(cs_sc_sql_firm_size("firms", "patents"), "firm_size")
  copy_to(cs_sc_sql_main_firm(pq("ip"), "firms", pq("firm_size")), "main_firm", 3)
  copy_to(cs_sc_sql_moves(pq("ip"), "firms"), "moves", 3)
}
if ("firms" %in% steps) {
  copy_to(cs_sc_sql_firm_patents("patents", "firms"), "firm_patents")
  copy_to(cs_sc_sql_firm_windows(pq("firm_patents"), "inventors"), "firm_windows", 3)
}

# --- 2. A1 inventors ------------------------------------------------------------------------------------------------
A1_NOTE <- paste("Rates are inventors with at least one target patent in the next five-year window, per 100 US inventors at risk (origin patent",
                 "in the window, no earlier target patent, any patent in the next window). Ratios are rate ratios (1 = no difference) with 95% intervals clustered by main firm.")
if ("a1" %in% steps) {
  iv <- ask("SELECT v.*, f.firm, f.firm_patents FROM ", pq("inventor_windows"), " v LEFT JOIN ", pq("main_firm"), " f USING (iid, w)")
  iv[W, end := i.end, on = "w"]
  iv[, `:=`(b_patents = cs_sc_bin_patents(n_pat), b_years = cs_sc_bin_years(end - first_year), b_firm = cs_sc_bin_firm(firm_patents),
            cluster = ifelse(is.na(firm), -iid, match(firm, unique(firm))))]
  mv <- ask("SELECT * FROM ", pq("moves"))
  mv[, kind := fcase(same_id, "same firm", !target_has_org, "unknown: no organization on the target patents",
                     !origin_has_org, "unknown: no organization in the origin window", default = "different firm")]
  as_pl <- cs_sc_assign(iv, "plurality"); as_any <- cs_sc_assign(iv, "any_membership")
  say(sprintf("%s inventor-windows; %s with a tie between origins", format(nrow(iv), big.mark = ","), format(uniqueN(as_pl$row[as_pl$weight < 1]), big.mark = ",")))

  # Cells: movers and inventors by origin, window, bins and firm cluster.
  make_cells <- function(oc, as, y = oc$y) {
    d <- as.data.table(as); d <- d[oc$status[row] == "at_risk"]
    d <- cbind(d, iv[d$row, .(w, b_patents, b_years, b_firm, cluster)]); d[, y := y[row] * weight]
    d[, .(y = sum(y), n = sum(weight)), by = .(origin, w, b_patents, b_years, b_firm, cluster)]
  }
  add_ratio <- function(r, tg, v, scope, spec, cells) {
    ev <- cells[, .(y = sum(y), n = sum(n)), by = origin]
    s <- function(o, col) sum(ev[[col]][ev$origin %in% o])
    a <- sub(" / .*$", "", r$contrast); b <- sub("^.* / ", "", r$contrast)
    r$movers_tested <- vapply(a, s, 0, col = "y"); r$at_risk_tested <- vapply(a, s, 0, col = "n")
    comp <- lapply(seq_along(b), function(i) if (b[i] %in% CS_SC_ORIGINS) b[i] else setdiff(CS_SC_ORIGINS, a[i]))
    r$movers_comparison <- vapply(comp, s, 0, col = "y"); r$at_risk_comparison <- vapply(comp, s, 0, col = "n")
    r$raw_ratio <- (r$movers_tested / r$at_risk_tested) / (r$movers_comparison / r$at_risk_comparison)
    ratios[[length(ratios) + 1]] <<- data.table(target = tg, target_role = role_of(tg), version = v, window = scope, specification = spec, r)
  }
  for (tg in ALL_T) for (v in CS_SC_VERSIONS) {
    if (file.exists(saved("a1", tg, v)) && !force) next
    rates <- list(); ratios <- list(); same <- list()
    oc <- cs_sc_outcome(iv, tg, v)
    st <- as.data.table(as_pl)[, .(origin, weight, status = oc$status[row], y = oc$y[row], w = iv$w[row])]
    sa <- as.data.table(as_any)[, .(origin, status = oc$status[row], y = oc$y[row], w = iv$w[row])]
    tab <- function(by_w) {
      by <- if (by_w) c("origin", "w") else "origin"
      a <- st[, .(inventors_in_origin = sum(weight), excluded_prior_target = sum(weight[status == "prior_target"]), excluded_inactive_next_window = sum(weight[status == "inactive_next"]),
                  at_risk = sum(weight[status == "at_risk"]), movers = sum((weight * y)[status == "at_risk"]),
                  at_risk_unweighted = sum(status == "at_risk"), movers_unweighted = sum(y, na.rm = TRUE)), by = by]
      b <- sa[, .(at_risk_any_membership = sum(status == "at_risk"), movers_any_membership = sum(y, na.rm = TRUE)), by = by]
      m <- merge(a, b, by = by); if (!by_w) m[, w := 0L]; m
    }
    r <- rbind(tab(TRUE), tab(FALSE))
    rates[[length(rates) + 1]] <- r[, .(target = tg, target_role = role_of(tg), version = v, origin, window = ifelse(w == 0, "pooled", W$window[pmax(w, 1)]),
      next_window = ifelse(w == 0, "pooled", W$next_window[pmax(w, 1)]), inventors_in_origin, excluded_prior_target, excluded_inactive_next_window, at_risk, movers,
      rate_per_100 = 100 * movers / at_risk, at_risk_unweighted, movers_unweighted, at_risk_any_membership, movers_any_membership,
      rate_per_100_any_membership = 100 * movers_any_membership / at_risk_any_membership)]

    cells <- make_cells(oc, as_pl)
    for (k in 0:4) {
      cc <- if (k == 0) cells else cells[w == k]; scope <- if (k == 0) "pooled" else W$window[k]
      for (o in CS_SC_ORIGINS) add_ratio(cs_sc_ratio_pooled(cc, o), tg, v, scope, "main", cc)
      add_ratio(cs_sc_ratio_each(cc), tg, v, scope, "main", cc)
    }
    # Checks, pooled windows
    add_ratio(cs_sc_ratio_pooled(cells, "autos", "none"), tg, v, "pooled", "check: window only, no other controls", cells)
    add_ratio(cs_sc_ratio_pooled(cells, "autos", "interacted"), tg, v, "pooled", "check: controls fully interacted", cells)
    ca <- make_cells(oc, as_any)
    for (o in CS_SC_ORIGINS) add_ratio(cs_sc_ratio_pooled(ca, o), tg, v, "pooled", "check: every origin of the inventor counts", ca)
    if (v == "outside_autos") {
      os <- cs_sc_outcome(iv, tg, v, strict = TRUE); cs <- make_cells(os, as_pl)
      add_ratio(cs_sc_ratio_pooled(cs, "autos"), tg, v, "pooled", "check: no earlier target patent of either kind", cs)
    }
    # Same or different firm
    k <- mv[target == tg & version == v][iv[, .(iid, w)], on = c("iid", "w")]
    stopifnot(nrow(k) == nrow(iv))
    for (kd in c("same firm", "different firm")) {
      yk <- as.integer(oc$y == 1 & k$kind %in% kd); yk[is.na(oc$y)] <- NA
      ck <- make_cells(oc, as_pl, yk)
      add_ratio(cs_sc_ratio_pooled(ck, "autos"), tg, v, "pooled", paste0("check: moves to the ", kd, " only"), ck)
    }
    s <- as.data.table(as_pl)[, .(origin, weight, w = iv$w[row], y = oc$y[row], kind = k$kind[row], same_word = k$same_word[row])][!is.na(y) & y == 1]
    sm <- function(d, lab) d[, .(movers = sum(weight), to_same_firm = sum(weight[kind == "same firm"]), to_different_firm = sum(weight[kind == "different firm"]),
      unknown_no_organization_on_target_patents = sum(weight[kind == "unknown: no organization on the target patents"]),
      unknown_no_organization_in_origin_window = sum(weight[kind == "unknown: no organization in the origin window"]),
      same_firm_id_or_same_first_word_of_name = sum(weight[same_word | kind == "same firm"])), by = origin][, `:=`(window = lab, target = tg, target_role = role_of(tg), version = v)]
    same[[length(same) + 1]] <- rbind(sm(s, "pooled"), rbindlist(lapply(1:4, function(j) sm(s[w == j], W$window[j]))))
    saveRDS(list(rates = rbindlist(rates), ratios = rbindlist(ratios), same = rbindlist(same)), saved("a1", tg, v))
    say("A1 ", tg, " ", v)
  }
  parts <- unlist(lapply(ALL_T, function(tg) lapply(CS_SC_VERSIONS, function(v) readRDS(saved("a1", tg, v)))), recursive = FALSE)
  rates <- rbindlist(lapply(parts, `[[`, "rates")); ratios <- rbindlist(lapply(parts, `[[`, "ratios")); same <- rbindlist(lapply(parts, `[[`, "same"))
  rates[, unit_note := A1_NOTE]
  setorder(rates, version, target, origin, window)
  ratios <- unique(ratios, by = c("target", "version", "window", "specification", "contrast"))
  ratios[, `:=`(ratio = exp(log_ratio), ci_low = exp(log_ratio - qnorm(0.975) * se), ci_high = exp(log_ratio + qnorm(0.975) * se))]
  # Autos' place when each origin is treated as the tested one (relabelling placebo).
  ratios[grepl("pooled other seven", contrast) & window == "pooled" & specification %in% c("main", "check: every origin of the inventor counts"),
         rank_among_eight := as.integer(frank(-ratio, na.last = "keep")), by = .(target, version, specification)]
  ratios[note == "" & (movers_tested < 10 | movers_comparison < 10), note := "fewer than 10 movers on one side: interval unreliable"]
  ratios[, raw_and_model_disagree := !is.na(ratio) & (raw_ratio > 1) != (ratio > 1)]
  ratios[, unit_note := A1_NOTE]
  setcolorder(ratios, c("target", "target_role", "version", "window", "specification", "contrast", "ratio", "ci_low", "ci_high", "raw_ratio", "raw_and_model_disagree", "rank_among_eight"))
  same[, `:=`(share_same_firm_of_known = to_same_firm / (to_same_firm + to_different_firm),
    unit_note = "Number of moving inventors (ties between origins split). Same firm = an organization on the next-window target patents is also on one of the inventor's patents in the origin window, by PatentsView id; ids split some firms (GM, Ford, Toyota, Delphi, Tesla), so the same-firm count is a floor. The first-word match is a ceiling and also joins unrelated names.")]
  setcolorder(same, c("target", "target_role", "version", "origin", "window")); setorder(same, version, target, origin, window)

  # Coverage of the control bins, on the batteries at-risk sample (samples for the other targets differ only by the few excluded).
  oc <- cs_sc_outcome(iv, "batteries", "outside_autos"); cl <- make_cells(oc, as_pl)
  side <- cl[, .(autos = sum(n[origin == "autos"]), comparison = sum(n[origin != "autos"])), by = .(w, b_patents, b_years, b_firm)]
  marg <- rbindlist(lapply(CS_SC_BINS, function(b) cl[, .(autos = sum(n[origin == "autos"]), comparison = sum(n[origin != "autos"])), by = .(bin = as.character(get(b)))][, control := b]))
  marg[, `:=`(autos_share = autos / sum(autos), comparison_share = comparison / sum(comparison)), by = control]
  cov <- rbind(marg[, .(control, bin, autos_inventors = autos, comparison_inventors = comparison, autos_share, comparison_share)],
               rbindlist(lapply(c(1, 50), function(m) side[, .(control = "all bins together", bin = sprintf("in a cell with at least %d inventors on the other side", m),
                 autos_inventors = sum(autos[comparison >= m]), comparison_inventors = sum(comparison[autos >= m]),
                 autos_share = sum(autos[comparison >= m]) / sum(autos), comparison_share = sum(comparison[autos >= m]) / sum(comparison))])))
  cov[, unit_note := "US inventors at risk of a first battery patent, four windows pooled (inventor-windows); shares are of all inventors on that side"]
  write_l(rates, "L1_inventor_transition_rates.csv"); write_l(ratios, "L1_inventor_ratios.csv")
  write_l(same, "L1_movers_same_or_new_firm.csv"); write_l(cov, "L1_control_coverage.csv")
  rm(iv, mv); invisible(gc())
}

# --- 3. A2 firms ----------------------------------------------------------------------------------------------------
A2_NOTE <- paste("Entry = two or more target patents in the next five-year window by a US firm with 10+ patents in the window and no earlier target patent.",
                 "change_over_mean_rate = (predicted entry probability of a firm fully in the tested origin less the comparison) / mean entry rate, 0 = no difference;",
                 "ratio = 1 + that number, 1 = no difference. 95% intervals clustered by firm.")
if ("a2" %in% steps) {
  fw <- ask("SELECT * FROM ", pq("firm_windows"))
  fw[, us := cs_sc_us_firm(n_us, n_located)]
  say(sprintf("firm-windows with 10+ patents: %d; US %d; not US %d; no located inventor %d", nrow(fw), sum(fw$us %in% TRUE), sum(fw$us %in% FALSE), sum(is.na(fw$us))))
  fw <- fw[us %in% TRUE]
  for (o in CS_SC_ORIGINS) fw[, paste0("s_", o) := get(paste0("f_", o)) / n_pat]
  fw[, `:=`(log_patents = log(n_pat), us_share = n_us / n_located, cluster = match(assignee_id, unique(assignee_id)))]
  S <- as.matrix(fw[, paste0("s_", CS_SC_ORIGINS), with = FALSE])
  fw[, group := ifelse(do.call(pmax, as.data.frame(S)) > 0.5, CS_SC_ORIGINS[max.col(S, "first")], "no origin above half")]
  rates <- list(); models <- list()
  for (tg in ALL_T) for (v in CS_SC_VERSIONS) {
    oc <- cs_sc_outcome(fw, tg, v, min_next = 2L, need_active = FALSE)
    r <- cbind(fw[, .(w, group, active_next)], oc)
    tab <- function(d, lab) d[, .(firms = .N, excluded_prior_target = sum(status == "prior_target"), at_risk = sum(status == "at_risk"), entries = sum(y, na.rm = TRUE),
                                  at_risk_active_next_window = sum(status == "at_risk" & active_next)), by = .(firm_group = group)][, window := lab]
    all <- copy(r)[, group := "all US firms"]; pool <- copy(r)[group %in% setdiff(CS_SC_ORIGINS, "autos")][, group := "seven comparison origins pooled"]
    rr <- rbind(r, all, pool)
    rates[[length(rates) + 1]] <- rbind(tab(rr, "pooled"), rbindlist(lapply(1:4, function(k) tab(rr[w == k], W$window[k]))))[, `:=`(target = tg, target_role = role_of(tg), version = v)]
    fit <- function(keep, scope, spec, link, y = oc$y) {
      d <- as.data.frame(fw)[keep, c(paste0("s_", CS_SC_ORIGINS), "log_patents", "n_fields", "us_share", "w", "cluster")]; d$y <- y[keep]
      models[[length(models) + 1]] <<- data.table(target = tg, target_role = role_of(tg), version = v, window = scope, specification = spec,
                                                   firms_at_risk = nrow(d), entries = sum(d$y), cs_sc_firm_model(d, "autos", link))
    }
    ar <- oc$status == "at_risk"
    for (k in 0:4) fit(ar & (k == 0 | fw$w == k), if (k == 0) "pooled" else W$window[k], "main", "logit")
    for (k in 0:4) fit(ar & (k == 0 | fw$w == k), if (k == 0) "pooled" else W$window[k], "check: linear probability model", "linear")
    fit(ar & fw$active_next, "pooled", "check: only firms with a patent in the next window", "logit")
    if (v == "outside_autos") {
      os <- cs_sc_outcome(fw, tg, v, min_next = 2L, need_active = FALSE, strict = TRUE)
      fit(os$status == "at_risk", "pooled", "check: no earlier target patent of either kind", "logit", os$y)
    }
    say("A2 ", tg, " ", v)
  }
  rates <- rbindlist(rates)
  rates[, `:=`(entry_rate_per_100 = 100 * entries / at_risk,
               unit_note = "US firm-windows with 10+ patents; a firm belongs to an origin when more than half of its patents in the window are in that field. Entry = two or more target patents in the next window; entry rate per 100 firms at risk")]
  setcolorder(rates, c("target", "target_role", "version", "firm_group", "window")); setorder(rates, version, target, firm_group, window)
  models <- rbindlist(models)
  z <- qnorm(0.975)
  models[, `:=`(change_over_mean_rate = change / mean_rate, change_low = (change - z * se_change) / mean_rate, change_high = (change + z * se_change) / mean_rate)]
  models[, `:=`(ratio = 1 + change_over_mean_rate, ci_low = 1 + change_low, ci_high = 1 + change_high, ratio_of_predicted_probabilities = p_tested / p_comparison)]
  models[grepl("mean of other seven", contrast) & specification == "main" & window == "pooled", rank_among_eight := as.integer(frank(-ratio, na.last = "keep")), by = .(target, version)]
  # Raw ratio for the autos / other-seven contrast, from firms with more than half of their patents in the origin.
  rw <- dcast(rates[firm_group %in% c("autos", "seven comparison origins pooled")], target + version + window ~ firm_group, value.var = "entry_rate_per_100")
  rw[, raw_ratio := autos / `seven comparison origins pooled`]
  models[rw, raw_ratio_majority_firms := i.raw_ratio, on = c("target", "version", "window")]
  models[!grepl("^autos / mean", contrast), raw_ratio_majority_firms := NA]
  models[note == "" & entries < 30, note := "fewer than 30 entries: interval unreliable"]
  models[, raw_and_model_disagree := !is.na(ratio) & !is.na(raw_ratio_majority_firms) & (raw_ratio_majority_firms > 1) != (ratio > 1)]
  models[, unit_note := A2_NOTE]
  setcolorder(models, c("target", "target_role", "version", "window", "specification", "contrast", "ratio", "ci_low", "ci_high", "change_over_mean_rate", "change_low", "change_high"))
  write_l(rates, "L2_firm_entry_rates.csv"); write_l(models, "L2_firm_entry_models.csv")
}

# --- 4. Reading rules, on the main version (and, for information, on the all-patents version) ---------------------------
if ("read" %in% steps) {
  rd <- function(f) fread(file.path(L_DIR, f), na.strings = "")
  a1 <- rd("L1_inventor_ratios.csv")[specification == "main" & contrast == "autos / pooled other seven"]
  a1[, `:=`(est = log_ratio, s = se)]
  a2 <- rd("L2_firm_entry_models.csv")[specification == "main" & contrast == "autos / mean of other seven"]
  a2[, `:=`(est = change_over_mean_rate, s = se_change / mean_rate)]
  read_one <- function(d, test, back) rbindlist(lapply(CS_SC_VERSIONS, function(v) {
    p <- d[version == v & window == "pooled"]; w4 <- d[version == v & window != "pooled"]
    h <- cs_sc_holm(p[match(CS_SC_TARGETS, target), est], p[match(CS_SC_TARGETS, target), s])
    rbindlist(lapply(c(CS_SC_TARGETS, CS_SC_UNRELATED), function(tg) {
      x <- p[target == tg]; wr <- w4[target == tg][order(window)]; i <- match(tg, CS_SC_TARGETS)
      gap <- vapply(CS_SC_UNRELATED, function(u) { y <- p[target == u]; cs_sc_clearly_smaller(x$est, x$s, y$est, y$s) }, NA)
      is_t <- !is.na(i)
      data.table(test = test, version = v, target = tg, target_role = role_of(tg), ratio = x$ratio, ci_low = x$ci_low, ci_high = x$ci_high,
        ratio_2001_2005 = wr$ratio[1], ratio_2006_2010 = wr$ratio[2], ratio_2011_2015 = wr$ratio[3], ratio_2016_2020 = wr$ratio[4],
        windows_at_or_above_1_25 = sum(wr$ratio >= CS_SC_MIN_RATIO, na.rm = TRUE), windows_also_with_interval_above_1 = sum(wr$ratio >= CS_SC_MIN_RATIO & wr$ci_low > 1, na.rm = TRUE),
        autos_rank_among_eight = x$rank_among_eight,
        pharmaceuticals_clearly_smaller = if (is_t) gap[[1]] else NA, food_clearly_smaller = if (is_t) gap[[2]] else NA,
        label = if (is_t) cs_sc_read(x$ratio, x$ci_low, x$ci_high, wr$ratio, x$rank_among_eight, all(gap)) else NA_character_,
        p_value = if (is_t) h$p[i] else NA, p_holm = if (is_t) h$p_holm[i] else NA, holm_interval_level = if (is_t) h$holm_level[i] else NA,
        holm_ci_low = if (is_t) back(h$lo[i]) else NA, holm_ci_high = if (is_t) back(h$hi[i]) else NA)
    }))
  }))
  out <- rbind(read_one(a1, "A1 inventors", exp), read_one(a2, "A2 firms", function(x) 1 + x))
  out[target_role == "target", verdict_for_target := cs_sc_verdict(label[test == "A1 inventors"], label[test == "A2 firms"]), by = .(version, target)]
  out[, `:=`(sets_the_verdict = version == "outside_autos",
             unit_note = "Ratios: 1 = no difference from the comparison origins. A1 = rate ratio; A2 = 1 + change in entry probability over the mean entry rate. Labels follow the frozen plan; only the outside_autos version sets the verdict. Holm intervals adjust for the four targets")]
  write_l(out, "L12_carryover_reading.csv")
}
DBI::dbDisconnect(con, shutdown = TRUE)
say("done")
