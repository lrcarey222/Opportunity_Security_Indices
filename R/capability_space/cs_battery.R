# Industrial Capability Space: Output K, the battery supply chain in eight stages (BSC-S1..S8). Pure helpers (no IO).
# Used by scripts/capability_space/diag_battery_chain.R, which reads the inputs (observation files, normalized
# tables, curated tables and mapping YAML) and writes outputs/capability_space/diagnostics/K_battery_supply_chain/.
#
# Descriptive only. Every function returns one measure (a count, a level, a share of a published total or a Balassa
# RCA) with its ingredients; nothing is weighted, summed across measures or turned into a score. Statuses are carried
# through: a share is computed only from values whose status carries a number (reported, zero, estimated_by_source),
# and a withheld, missing or not-available cell stays NA with its status. Industry, trade and patent data are never
# assigned to capability nodes; stages are tags on codes, activities and records.

# ---- stages -----------------------------------------------------------------------------------------------------
CS_BAT_STAGES <- data.frame(
  stage_id = paste0("BSC-S", 1:8),
  stage = c("mining_extraction", "refining_conversion", "components_materials", "cell_manufacturing",
            "modules_packs_bms", "end_uses", "recycling_recovery", "production_equipment"),
  stage_label = c("S1 Mining and extraction", "S2 Refining and conversion", "S3 Components and materials",
                  "S4 Cell manufacturing", "S5 Modules, packs, BMS", "S6 End uses (EV, storage)",
                  "S7 Recycling and recovery", "S8 Production equipment"),
  stringsAsFactors = FALSE)

# Values with these statuses carry a number; every other status carries NA (vocab.yml observation_status).
CS_BAT_VALUE_STATUSES <- c("reported", "zero", "estimated_by_source")

# Facility status groups (for the chart and the capacity table; the detailed status is kept in K5a).
CS_BAT_FACILITY_STATUS_GROUPS <- c(
  operating = "operating or ramping", ramping = "operating or ramping",
  under_construction = "under construction",
  announced = "announced, planned or pre-FID", planned = "announced, planned or pre-FID",
  pre_fid = "announced, planned or pre-FID",
  paused = "paused", cancelled = "cancelled")
CS_BAT_FACILITY_STATUS_GROUP_ORDER <- c("operating or ramping", "under construction", "announced, planned or pre-FID",
                                        "paused", "cancelled")

cs_bat_chr1 <- function(x) if (is.null(x) || !length(x)) NA_character_ else as.character(x)[1]
cs_bat_stage_label <- function(stage_id) CS_BAT_STAGES$stage_label[match(stage_id, CS_BAT_STAGES$stage_id)]
cs_bat_stage_slug <- function(stage_id) CS_BAT_STAGES$stage[match(stage_id, CS_BAT_STAGES$stage_id)]
cs_bat_split <- function(x, sep = ";") {
  x <- unlist(strsplit(as.character(x[!is.na(x)]), sep, fixed = TRUE))
  x <- trimws(x)
  x[nzchar(x)]
}

# ---- ontology and mappings --------------------------------------------------------------------------------------
# A capability id is CAP-XXX-NNN; anything longer is a manifestation (sub-capability) of that parent.
cs_bat_is_manifestation <- function(id) !grepl("^CAP-[A-Z]{3}-[0-9]{3}$", id)
cs_bat_base_capability <- function(id) sub("^(CAP-[A-Z]{3}-[0-9]{3}).*$", "\\1", id)

# Activity -> stage from the battery extension YAML (parsed list): its own activities carry `stage`; activities in
# other mapping files are tagged through `stage_coverage`. origin says which, and drives the before/after counts.
cs_bat_activity_stages <- function(ext) {
  own <- do.call(rbind, lapply(ext$activities, function(x) data.frame(
    activity_id = x$id, stage_id = cs_bat_chr1(x$stage), origin = "battery_extension", stringsAsFactors = FALSE)))
  cov <- do.call(rbind, lapply(ext$stage_coverage, function(x) data.frame(
    activity_id = x$activity, stage_id = x$stage, origin = "existing_mapping", stringsAsFactors = FALSE)))
  out <- rbind(own, cov)
  bad <- setdiff(out$stage_id, CS_BAT_STAGES$stage_id)
  if (length(bad)) stop("Unknown stage id(s) in the battery extension: ", paste(bad, collapse = ", "))
  out[order(out$stage_id, out$activity_id), , drop = FALSE]
}

# Unmapped requirements (extension YAML) with the stage of their activity.
cs_bat_unmapped <- function(ext, act_stage) {
  if (!length(ext$unmapped_requirements)) return(data.frame(activity_id = character(), need = character(), stage_id = character()))
  u <- do.call(rbind, lapply(ext$unmapped_requirements, function(x) data.frame(
    activity_id = x$activity, need = x$need, nearest_existing_cap = cs_bat_chr1(x$nearest_existing_cap),
    stringsAsFactors = FALSE)))
  u$stage_id <- act_stage$stage_id[match(u$activity_id, act_stage$activity_id)]
  u
}

# Per stage: activities, requirement rows, capabilities and manifestations used, unmapped requirements. n_before
# counts only activities that existed before the battery extension (origin existing_mapping) and their requirements.
# apps: capability applications (activity_id, capability_id), e.g. cs_compile_activities()$applications bound across
# mapping files.
cs_bat_coverage_activities <- function(act_stage, apps, unmapped = NULL) {
  a <- merge(act_stage, apps[, c("activity_id", "capability_id")], by = "activity_id", all.x = TRUE)
  rows <- list()
  for (s in CS_BAT_STAGES$stage_id) {
    st <- act_stage[act_stage$stage_id == s, ]
    sa <- a[a$stage_id == s & !is.na(a$capability_id), ]
    pre <- sa[sa$origin == "existing_mapping", ]
    caps <- function(d, man) sort(unique(d$capability_id[cs_bat_is_manifestation(d$capability_id) == man]))
    um <- if (is.null(unmapped)) character() else unmapped$need[unmapped$stage_id %in% s]
    add <- function(dim, now, before, detail) rows[[length(rows) + 1]] <<- data.frame(
      stage_id = s, dimension = dim, n_now = now, n_before = before, detail = detail, stringsAsFactors = FALSE)
    add("activities (ACT, BES, BSC)", nrow(st), sum(st$origin == "existing_mapping"), paste(st$activity_id, collapse = ";"))
    add("requirement rows", nrow(sa), nrow(pre), "")
    add("capabilities used (CAP-XXX-NNN)", length(caps(sa, FALSE)), length(caps(pre, FALSE)), paste(caps(sa, FALSE), collapse = ";"))
    add("manifestations used (sub-capabilities)", length(caps(sa, TRUE)), length(caps(pre, TRUE)), paste(caps(sa, TRUE), collapse = ";"))
    add("unmapped requirements (listed, not forced onto a capability)", length(um), 0L, paste(um, collapse = " | "))
  }
  do.call(rbind, rows)
}

# NAICS codes by stage. Rule, all from config/capability_space/module.yml and the extension mapping:
#   (1) industries with role battery_chain, at every stage in their `stages` list;
#   (2) module industries cited in a battery-extension activity's naics, at that activity's stage (e.g. 333249);
#   (3) module industries of group `batteries` (335911, 335910) at BSC-S4 (module.yml comment: cell manufacturing).
# pre_existing = the code was in module.yml before the battery_chain block (role other than battery_chain).
cs_bat_naics_stages <- function(industries, ext) {
  ind <- do.call(rbind, lapply(industries, function(x) data.frame(
    naics = as.character(x$naics), label = x$label, role = x$role, group = cs_bat_chr1(x$group),
    stages = paste(unlist(x$stages), collapse = ";"), stringsAsFactors = FALSE)))
  r1 <- do.call(rbind, lapply(which(ind$role == "battery_chain"), function(i)
    data.frame(naics = ind$naics[i], stage_id = cs_bat_split(ind$stages[i]), rule = "module.yml battery_chain stages",
               stringsAsFactors = FALSE)))
  r2 <- do.call(rbind, lapply(ext$activities, function(x) {
    n <- intersect(as.character(unlist(x$naics)), ind$naics[ind$role != "battery_chain"])
    if (!length(n)) return(NULL)
    data.frame(naics = n, stage_id = x$stage, rule = paste0("cited by ", x$id), stringsAsFactors = FALSE)
  }))
  r3 <- if (any(ind$group %in% "batteries"))
    data.frame(naics = ind$naics[ind$group %in% "batteries"], stage_id = "BSC-S4",
               rule = "module.yml group batteries (cell manufacturing)", stringsAsFactors = FALSE)
  out <- rbind(r1, r2, r3)
  out <- do.call(rbind, lapply(split(out, paste(out$naics, out$stage_id)), function(d)
    data.frame(naics = d$naics[1], stage_id = d$stage_id[1], rule = paste(unique(d$rule), collapse = "; "),
               stringsAsFactors = FALSE)))
  out$label <- ind$label[match(out$naics, ind$naics)]
  out$role <- ind$role[match(out$naics, ind$naics)]
  out$pre_existing <- out$role != "battery_chain"
  out <- out[order(out$stage_id, out$naics), ]
  rownames(out) <- NULL
  out
}

# ---- HS codes ---------------------------------------------------------------------------------------------------
# Per code of battery_chain_hs6.csv: is there Census trade (any non-zero US import or export, any year), is there an
# Atlas HS92 series for its HS92 equivalent, and is that equivalent meaningful (hs92_meaningful == yes)?
cs_bat_hs_coverage <- function(hs, census_codes, atlas_hs92_codes) {
  out <- hs[, c("hs6", "stage_id", "product", "specificity", "census_hs_versions", "hs92_equivalent",
                "hs92_meaningful", "in_trade_basket_before_2026_12_21")]
  out$census_data <- out$hs6 %in% census_codes
  out$atlas_series <- !is.na(out$hs92_equivalent) & nzchar(out$hs92_equivalent) & out$hs92_equivalent %in% atlas_hs92_codes
  out$atlas_data_usable <- out$atlas_series & out$hs92_meaningful %in% "yes"
  out$coverage <- ifelse(out$census_data & out$atlas_data_usable, "Census and Atlas (meaningful HS92)",
                  ifelse(out$census_data, "Census only (no meaningful HS92 equivalent)",
                  ifelse(out$atlas_data_usable, "Atlas only", "none")))
  out
}

# ---- US imports (Census, general imports) -----------------------------------------------------------------------
# imp: code, partner (ISO3 country codes plus WLD for the published world total), year, value (USD), status.
# hs: battery_chain_hs6.csv. Each HS code sits in exactly one stage there; the function stops otherwise.
cs_bat_check_hs <- function(hs) {
  d <- hs$hs6[duplicated(hs$hs6)]
  if (length(d)) stop("HS code(s) listed twice in battery_chain_hs6.csv: ", paste(d, collapse = ", "))
  invisible(TRUE)
}

cs_bat_code_class <- function(specificity) {
  ifelse(specificity %in% "battery-specific", "battery-specific",
         ifelse(specificity %in% "mixed heading", "mixed heading", "broad"))
}

# World-total imports by stage x code class x year. code_class 'all codes' sums every code in the stage; the other
# rows split it by the code's specificity (battery-specific / mixed heading / broad), so mixed headings are visible
# and never hidden inside a battery total.
cs_bat_imports_by_stage <- function(imp, hs) {
  cs_bat_check_hs(hs)
  w <- imp[imp$partner == "WLD" & imp$status %in% CS_BAT_VALUE_STATUSES, ]
  w$stage_id <- hs$stage_id[match(w$code, hs$hs6)]
  w$code_class <- cs_bat_code_class(hs$specificity[match(w$code, hs$hs6)])
  w <- w[!is.na(w$stage_id), ]
  w2 <- rbind(w, transform(w, code_class = "all codes"))
  key <- paste(w2$stage_id, w2$code_class, w2$year, sep = "|")
  out <- do.call(rbind, lapply(split(w2, key), function(d) data.frame(
    stage_id = d$stage_id[1], code_class = d$code_class[1], year = d$year[1],
    imports_usd = sum(d$value), n_codes_with_value = sum(d$value > 0),
    codes_with_value = paste(sort(d$code[d$value > 0]), collapse = ";"), stringsAsFactors = FALSE)))
  out$stage_label <- cs_bat_stage_label(out$stage_id)
  out <- out[order(out$stage_id, factor(out$code_class, c("all codes", "battery-specific", "mixed heading", "broad")),
                   out$year), ]
  rownames(out) <- NULL
  out
}

# Share of a partner group in US general imports, by stage x code class x year and by code x year.
# members: data.frame(iso3, since_year): a partner counts from since_year on (use -Inf for always).
cs_bat_partner_share <- function(imp, hs, members, group_label) {
  cs_bat_check_hs(hs)
  ok <- imp$status %in% CS_BAT_VALUE_STATUSES
  imp <- imp[ok & imp$code %in% hs$hs6, ]
  imp$stage_id <- hs$stage_id[match(imp$code, hs$hs6)]
  imp$code_class <- cs_bat_code_class(hs$specificity[match(imp$code, hs$hs6)])
  since <- members$since_year[match(imp$partner, members$iso3)]
  imp$in_group <- cs_bat_is_country(imp$partner) & !is.na(since) & imp$year >= since
  share_of <- function(d, level, id, cls) {
    tot <- sum(d$value[d$partner == "WLD"]); grp <- sum(d$value[d$in_group])
    data.frame(level = level, id = id, stage_id = d$stage_id[1], code_class = cls, year = d$year[1],
               group = group_label, group_imports_usd = grp, world_imports_usd = tot,
               share = if (tot > 0) grp / tot else NA_real_,
               share_status = if (tot > 0) "derived" else "not_applicable (no US imports)",
               stringsAsFactors = FALSE)
  }
  imp2 <- rbind(imp, transform(imp, code_class = "all codes"))
  st <- do.call(rbind, lapply(split(imp2, paste(imp2$stage_id, imp2$code_class, imp2$year)), function(d)
    share_of(d, "stage", d$stage_id[1], d$code_class[1])))
  cd <- do.call(rbind, lapply(split(imp, paste(imp$code, imp$year)), function(d)
    share_of(d, "hs6", d$code[1], d$code_class[1])))
  out <- rbind(st, cd)
  out$stage_label <- cs_bat_stage_label(out$stage_id)
  out <- out[order(out$level != "stage", out$stage_id, out$id, out$code_class, out$year), ]
  rownames(out) <- NULL
  out
}

# Census partner ids: ISO3 for countries (and territories), WLD for the world row, EU27 and CENSUS-<code> for country
# groups (USMCA, APEC, OECD, continents...). Only country rows are ranked or grouped; groups overlap countries.
cs_bat_is_country <- function(partner) grepl("^[A-Z]{3}$", partner) & partner != "WLD"

# Largest partner countries of each stage (all codes) in the given years, with their share of the world total.
cs_bat_top_partners <- function(imp, hs, years, n = 5) {
  imp <- imp[imp$status %in% CS_BAT_VALUE_STATUSES & imp$code %in% hs$hs6 & imp$year %in% years, ]
  imp$stage_id <- hs$stage_id[match(imp$code, hs$hs6)]
  out <- do.call(rbind, lapply(split(imp, paste(imp$stage_id, imp$year)), function(d) {
    tot <- sum(d$value[d$partner == "WLD"])
    c <- d[cs_bat_is_country(d$partner), ]
    if (!nrow(c) || tot <= 0) return(NULL)
    p <- stats::aggregate(value ~ partner, data = c, FUN = sum)
    p <- p[order(-p$value, p$partner), ][seq_len(min(n, nrow(p))), ]
    data.frame(stage_id = d$stage_id[1], year = d$year[1], rank = seq_len(nrow(p)), partner = p$partner,
               imports_usd = p$value, world_imports_usd = tot, share = p$value / tot,
               countries_sum_minus_world_usd = sum(c$value) - tot, stringsAsFactors = FALSE)
  }))
  out$stage_label <- cs_bat_stage_label(out$stage_id)
  out <- out[order(out$stage_id, out$year, out$rank), ]
  rownames(out) <- NULL
  out
}

# US FTA partners in force from an agreements table (iso3, agreement, membership_status, since): the year a
# partner first counts is the year of `since` when it falls on 1 January, the next year otherwise.
cs_bat_fta_members <- function(agreements, agreement = "U.S. FTA") {
  a <- agreements[agreements$agreement == agreement & agreements$membership_status == "in_force", ]
  a <- a[!duplicated(a$iso3), ]
  d <- as.Date(a$since)
  y <- as.integer(format(d, "%Y")) + ifelse(format(d, "%m-%d") == "01-01", 0L, 1L)
  data.frame(iso3 = a$iso3, since = a$since, since_year = y, stringsAsFactors = FALSE)
}

# ---- export RCA by stage (Atlas HS92) ---------------------------------------------------------------------------
# Balassa RCA of a stage = (country's exports of the stage's HS92 codes / country's total exports) /
#                          (world exports of those codes / world total exports).
# Only HS92 equivalents whose hs92_meaningful is in `meaningful` are used; an HS92 code serving two HS6 codes of one
# stage is counted once. atlas: year, country_iso3_code, product_hs92_code, export_value, world_product, world_total
# (Atlas basket table). totals: country_iso3_code, year, export_value (Atlas country totals).
cs_bat_stage_codes_hs92 <- function(hs, meaningful = "yes") {
  h <- hs[hs$hs92_meaningful %in% meaningful & !is.na(hs$hs92_equivalent) & nzchar(hs$hs92_equivalent), ]
  u <- unique(h[, c("stage_id", "hs92_equivalent")])
  u$hs6_codes <- vapply(seq_len(nrow(u)), function(i)
    paste(h$hs6[h$stage_id == u$stage_id[i] & h$hs92_equivalent == u$hs92_equivalent[i]], collapse = ";"), character(1))
  u[order(u$stage_id, u$hs92_equivalent), ]
}

cs_bat_stage_rca <- function(atlas, totals, stage_codes, countries) {
  out <- list()
  wt <- unique(atlas[, c("year", "world_total")])
  if (any(duplicated(wt$year))) stop("Atlas world_total differs within a year.")
  for (s in unique(stage_codes$stage_id)) {
    codes <- stage_codes$hs92_equivalent[stage_codes$stage_id == s]
    a <- atlas[atlas$product_hs92_code %in% codes, ]
    wp <- unique(a[, c("year", "product_hs92_code", "world_product")])
    ws <- stats::aggregate(world_product ~ year, data = wp, FUN = sum)
    for (cty in countries) {
      ca <- a[a$country_iso3_code == cty, ]
      for (y in sort(unique(wt$year))) {
        cy <- ca[ca$year == y, ]
        tot <- totals$export_value[totals$country_iso3_code == cty & totals$year == y]
        wsy <- ws$world_product[ws$year == y]; wty <- wt$world_total[wt$year == y]
        ex <- if (nrow(cy)) sum(cy$export_value) else NA_real_
        ok <- nrow(cy) > 0 && length(tot) == 1 && !is.na(tot) && tot > 0 && length(wsy) == 1 && wsy > 0
        out[[length(out) + 1]] <- data.frame(
          stage_id = s, country = cty, year = y,
          rca = if (ok) (ex / tot) / (wsy / wty) else NA_real_,
          status = if (ok) (if (ex == 0) "zero" else "derived") else "not_available",
          country_stage_exports_usd = ex, country_total_exports_usd = if (length(tot) == 1) tot else NA_real_,
          world_stage_exports_usd = if (length(wsy) == 1) wsy else NA_real_, world_total_exports_usd = wty,
          n_codes = length(codes), n_codes_with_country_row = length(unique(cy$product_hs92_code)),
          hs92_codes = paste(codes, collapse = ";"), stringsAsFactors = FALSE)
      }
    }
  }
  out <- do.call(rbind, out)
  out$stage_label <- cs_bat_stage_label(out$stage_id)
  out
}

# ---- minerals (IEA, USGS observations) --------------------------------------------------------------------------
# Mineral and stage from the observation's classification_code: IEA 'Lithium - Mining' / 'Graphite - Battery grade',
# USGS 'LITHIUM: Mine production'. IEA mining blocks -> BSC-S1, refining and battery-grade blocks -> BSC-S2; USGS
# mine production -> BSC-S1.
cs_bat_mineral_keys <- function(obs) {
  code <- obs$classification_code
  iea <- obs$source_id == "iea_critical_minerals"
  mineral <- ifelse(iea, tolower(sub("\\s*-.*$", "", code)), tolower(sub("\\s*:.*$", "", code)))
  mineral <- sub("^graphite \\(natural\\)$", "graphite", mineral)
  part <- ifelse(iea, sub("^.*-\\s*", "", code), sub("^.*:\\s*", "", code))
  stage <- ifelse(iea, ifelse(grepl("^Mining", part), "BSC-S1", "BSC-S2"), "BSC-S1")
  data.frame(mineral = mineral, measure = part, stage_id = stage, stringsAsFactors = FALSE)
}

# What a mineral value is, by source and evidence type. IEA's 2025 column is the earliest year of its 'base case'
# supply table and the sheet does not state whether it is actual production or an estimate, so it is labelled as the
# base-year value of that table, not as history or observed production.
cs_bat_mineral_value_basis <- function(source_id, evidence_type) {
  ifelse(source_id == "iea_critical_minerals",
         ifelse(evidence_type == "modeled", "IEA base-case projection (modeled)",
                "IEA base-year value (from the base-case table)"),
         ifelse(source_id == "usgs_mcs", "USGS mine production as published", NA_character_))
}

# Country shares of the published world total, by source x indicator x year. Rows: every country row and the
# source's residual row (IEA-ROW, USGS-OTHER), with the published world row as denominator. A country row
# without a number keeps its status and an NA share. rank_among_listed ranks listed countries with a number.
cs_bat_mineral_shares <- function(obs) {
  obs <- cbind(obs, cs_bat_mineral_keys(obs))
  obs$period <- as.integer(obs$period)
  obs$value_basis <- cs_bat_mineral_value_basis(obs$source_id, obs$evidence_type)
  out <- do.call(rbind, lapply(split(obs, paste(obs$indicator_id, obs$period)), function(d) {
    w <- d[d$geo_level == "world", ]
    if (nrow(w) != 1) stop("Expected one world row for ", d$indicator_id[1], " ", d$period[1])
    r <- d[d$geo_level != "world", ]
    has <- r$status %in% CS_BAT_VALUE_STATUSES & !is.na(r$value)
    tot <- if (w$status %in% CS_BAT_VALUE_STATUSES) w$value else NA_real_
    r$share <- ifelse(has & !is.na(tot) & tot > 0, r$value / tot, NA_real_)
    cr <- r$geo_level == "country" & has
    r$rank_among_listed <- NA_integer_
    r$rank_among_listed[cr] <- rank(-r$value[cr], ties.method = "min")
    r$world_total <- tot; r$world_status <- w$status; r$world_quality_note <- w$quality_note
    r
  }))
  out <- out[order(out$source_id, out$mineral, out$stage_id, out$period, is.na(out$rank_among_listed),
                   out$rank_among_listed, out$geo_id), ]
  rownames(out) <- NULL
  out
}

# Concentration summary per source x indicator x year: world total, top-1 and top-3 listed countries and their
# summed share, US value/status/share, residual share, and the check sum of listed rows against the total.
cs_bat_mineral_summary <- function(shares) {
  out <- do.call(rbind, lapply(split(shares, paste(shares$indicator_id, shares$period)), function(d) {
    c <- d[d$geo_level == "country" & !is.na(d$rank_among_listed), ]
    c <- c[order(c$rank_among_listed, c$geo_id), ]
    t3 <- utils::head(c, 3)
    us <- d[d$geo_id == "USA", ]
    res <- d[d$geo_level == "region_custom", ]
    listed_sum <- sum(d$value[d$status %in% CS_BAT_VALUE_STATUSES], na.rm = TRUE)
    data.frame(
      source_id = d$source_id[1], indicator_id = d$indicator_id[1], mineral = d$mineral[1], measure = d$measure[1],
      stage_id = d$stage_id[1], year = d$period[1], evidence_type = d$evidence_type[1], value_basis = d$value_basis[1],
      unit = d$unit[1],
      world_total = d$world_total[1], world_status = d$world_status[1],
      n_countries_listed = sum(d$geo_level == "country"),
      top1 = if (nrow(c)) c$geo_id[1] else NA_character_, top1_share = if (nrow(c)) c$share[1] else NA_real_,
      top3 = paste(t3$geo_id, collapse = ";"), top3_share = if (nrow(t3) == 3) sum(t3$share) else NA_real_,
      us_value = if (nrow(us)) us$value[1] else NA_real_,
      us_status = if (nrow(us)) us$status[1] else "not listed separately (inside the residual row, or absent)",
      us_share = if (nrow(us)) us$share[1] else NA_real_,
      us_rank_among_listed = if (nrow(us)) us$rank_among_listed[1] else NA_integer_,
      residual_share = if (nrow(res)) sum(res$share, na.rm = TRUE) else NA_real_,
      listed_plus_residual_over_total = if (!is.na(d$world_total[1]) && d$world_total[1] > 0) listed_sum / d$world_total[1] else NA_real_,
      world_quality_note = d$world_quality_note[1], stringsAsFactors = FALSE)
  }))
  out <- out[order(out$source_id, out$stage_id, out$mineral, out$year), ]
  rownames(out) <- NULL
  out
}

# ---- patents (USPTO grants, battery-stage CPC overlay) ----------------------------------------------------------
# counts: code (BSC-S2..S8 or BSC-ANY), year, country, whole, frac. A patent's fractional counts sum to 1 across
# inventor countries, so the sum of frac over countries = patents granted in the stage (with a located inventor).
cs_bat_patent_stage <- function(counts, focal = "USA") {
  out <- do.call(rbind, lapply(split(counts, paste(counts$code, counts$year)), function(d) {
    tot <- sum(d$frac); u <- d[d$country == focal, ]
    data.frame(code = d$code[1], year = d$year[1], patents = tot,
               focal_frac = if (nrow(u)) sum(u$frac) else 0, focal_whole = if (nrow(u)) sum(u$whole) else 0,
               stringsAsFactors = FALSE)
  }))
  out$focal_share_frac <- ifelse(out$patents > 0, out$focal_frac / out$patents, NA_real_)
  out$focal_share_whole <- ifelse(out$patents > 0, out$focal_whole / out$patents, NA_real_)
  out$stage_label <- ifelse(out$code == "BSC-ANY", "Any battery-stage scope", cs_bat_stage_label(out$code))
  out <- out[order(out$code, out$year), ]
  rownames(out) <- NULL
  out
}

# ---- events -----------------------------------------------------------------------------------------------------
# events: list of parsed EVT-*.yml. One row per event x stage for events with affected_stages; untagged events are
# returned separately (no stage is inferred for them).
cs_bat_events_by_stage <- function(events) {
  rows <- list(); untagged <- character()
  for (e in events) {
    st <- unlist(e$affected_stages)
    if (!length(st)) { untagged <- c(untagged, e$event_id); next }
    for (s in st) rows[[length(rows) + 1]] <- data.frame(
      stage_id = s, event_id = e$event_id, name = cs_bat_chr1(e$name), start_date = cs_bat_chr1(e$start_date),
      end_date = cs_bat_chr1(e$end_date), geo_ids = paste(unlist(e$geo_ids), collapse = ";"),
      event_types = paste(unlist(e$event_types), collapse = ";"), suitability = cs_bat_chr1(e$suitability),
      n_stages_tagged = length(st), stage_note = gsub("\\s+", " ", trimws(cs_bat_chr1(e$stage_note))),
      stringsAsFactors = FALSE)
  }
  tagged <- if (length(rows)) do.call(rbind, rows) else NULL
  if (!is.null(tagged)) {
    bad <- setdiff(tagged$stage_id, CS_BAT_STAGES$stage_id)
    if (length(bad)) stop("Unknown stage id(s) in events: ", paste(bad, collapse = ", "))
    tagged$stage_label <- cs_bat_stage_label(tagged$stage_id)
    tagged <- tagged[order(tagged$stage_id, tagged$start_date, tagged$event_id), ]
    rownames(tagged) <- NULL
  }
  list(by_stage = tagged, untagged = sort(untagged))
}

# ---- facilities (curated table) ---------------------------------------------------------------------------------
cs_bat_facility_status_group <- function(status) {
  g <- unname(CS_BAT_FACILITY_STATUS_GROUPS[status])
  g[is.na(g)] <- "(status not in groups)"
  g
}

# Nameplate capacity by stage x segment x unit x status group x licence class. Capacity is summed only within one
# unit as published (never converted); records without a capacity count in n_records but not in the sum.
# licence_class: 'GCIM-linked (terms unsettled)' if capacity_gcim_flag != none, else 'no GCIM link'.
cs_bat_facility_capacity <- function(fac) {
  fac <- as.data.frame(fac, stringsAsFactors = FALSE)
  fac$status_group <- cs_bat_facility_status_group(fac$status)
  fac$licence_class <- ifelse(fac$capacity_gcim_flag %in% "none", "no GCIM link", "GCIM-linked (terms unsettled)")
  fac$capacity_unit[is.na(fac$capacity_unit) | !nzchar(fac$capacity_unit)] <- "(no capacity published)"
  cap <- suppressWarnings(as.numeric(fac$capacity_value))
  key <- paste(fac$stage, fac$segment, fac$capacity_unit, fac$status_group, fac$licence_class, sep = "|")
  out <- do.call(rbind, lapply(split(seq_len(nrow(fac)), key), function(i) data.frame(
    stage_id = fac$stage[i[1]], segment = fac$segment[i[1]], capacity_unit = fac$capacity_unit[i[1]],
    status_group = fac$status_group[i[1]], licence_class = fac$licence_class[i[1]],
    n_records = length(i), n_with_capacity = sum(!is.na(cap[i])),
    capacity_sum = if (any(!is.na(cap[i]))) sum(cap[i], na.rm = TRUE) else NA_real_,
    n_naatbatt_notice_required = sum(grepl("naatbatt_free_with_notice", fac$data_licence[i])),
    stringsAsFactors = FALSE)))
  out$stage_label <- cs_bat_stage_label(out$stage_id)
  out <- out[order(out$stage_id, out$segment, out$capacity_unit,
                   factor(out$status_group, CS_BAT_FACILITY_STATUS_GROUP_ORDER), out$licence_class), ]
  rownames(out) <- NULL
  out
}
