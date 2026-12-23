# Deploy priority (High / Medium / Low) for Deployment & Use cells from three lenses: security, demand and climate
# (config/deploy_priority.yml; user decision 2026-12-11). Pure: no IO; scripts/64_build_deploy_priority.R reads and
# writes. Phase 1 computes it beside Accelerate / Watch for review; the engine switch follows.

DP_LEVELS <- c("high", "medium", "low", "not_assessed")
DP_LENSES <- c("security", "demand", "climate")

dp_slug <- function(tech) gsub(" ", "-", tolower(tech))

# A deployment case lens: strong / weak / NA from dn_case_<case> (percentile within the technology) and
# dn_case_<case>_material. NA when the case is not assessed.
dp_case_lens <- function(tbl, case, min_pct) {
  p <- suppressWarnings(as.numeric(tbl[[paste0("dn_case_", case)]]))
  mat <- tbl[[paste0("dn_case_", case, "_material")]]
  mat <- if (is.null(mat)) rep(NA, nrow(tbl)) else as.logical(mat)
  ifelse(is.na(p), NA_character_, ifelse(p >= min_pct & mat %in% TRUE, "strong", "weak"))
}

# Climate lens per Deployment cell. Inputs:
#   tbl     Deployment cells: iso3, tech, and dnm_fossil_power_share (%) when available
#   bnef    national lens (ta_bnef_countries(); private): iso3, aib_tech (slug), share, efficiency, phase_down,
#           assessed. NULL when BNEF is not available.
#   world   IEA World lens by AIB sector (ta_aib_view()): aib_tech (slug), share
# Returns climate (strong / weak / NA), climate_basis, climate_share, climate_efficiency.
dp_climate_lens <- function(tbl, bnef, world, cfg) {
  cc <- cfg$climate
  n <- nrow(tbl)
  out <- data.frame(climate = rep(NA_character_, n), climate_basis = NA_character_, climate_share = NA_real_,
                    climate_efficiency = NA_real_, stringsAsFactors = FALSE)
  slug <- dp_slug(tbl$tech)
  fossil_share <- if ("dnm_fossil_power_share" %in% names(tbl)) suppressWarnings(as.numeric(tbl$dnm_fossil_power_share)) else rep(NA_real_, n)
  # BNEF efficiency bar per technology: the quantile across the NEO economies
  bar <- list()
  if (!is.null(bnef) && nrow(bnef)) {
    for (s in unique(bnef$aib_tech)) {
      e <- bnef$efficiency[bnef$aib_tech == s & !is.na(bnef$efficiency)]
      bar[[s]] <- if (length(e)) stats::quantile(e, cc$bnef_efficiency_quantile, names = FALSE) else NA_real_
    }
  }
  key_b <- if (!is.null(bnef)) paste(bnef$iso3, bnef$aib_tech) else character(0)
  bnef_iso <- if (!is.null(bnef)) unique(bnef$iso3[bnef$assessed %in% TRUE]) else character(0)
  for (i in seq_len(n)) {
    t <- tbl$tech[i]; s <- slug[i]
    if (t %in% cc$fossil_techs) { out$climate[i] <- "weak"; out$climate_basis[i] <- "phase_down"; next }
    if (t %in% names(cc$enabling)) next   # second pass
    j <- match(paste(tbl$iso3[i], s), key_b)
    b_ok <- !is.na(j) && isTRUE(bnef$assessed[j]) && !is.na(bnef$share[j])
    w <- match(s, world$aib_tech); w_share <- if (is.na(w)) NA_real_ else world$share[w]
    if (t %in% cc$power_techs) {
      if (b_ok) {
        sh <- bnef$share[j]; ef <- bnef$efficiency[j]
        out$climate_share[i] <- sh; out$climate_efficiency[i] <- ef; out$climate_basis[i] <- "bnef_national"
        out$climate[i] <- if (sh >= cc$min_share && !is.na(ef) && !is.na(bar[[s]] %||% NA) && ef >= bar[[s]]) "strong" else "weak"
      } else if (tbl$iso3[i] %in% bnef_iso || !(t %in% cc$fallback_techs)) {
        # BNEF models the economy but not this technology there, or no resource-neutral fallback: context only
        if (!is.na(w_share)) { out$climate_share[i] <- w_share; out$climate_basis[i] <- "iea_world_context" }
      } else if (!is.na(w_share)) {
        out$climate_share[i] <- w_share; out$climate_basis[i] <- "iea_world_fossil_share"
        if (is.na(fossil_share[i])) { out$climate[i] <- NA_character_; out$climate_basis[i] <- "iea_world_no_grid_data" }
        else out$climate[i] <- if (w_share >= cc$min_share && fossil_share[i] >= cc$min_fossil_power_share) "strong" else "weak"
      }
    } else if (t %in% cc$share_only_techs) {
      if (b_ok) {
        sh <- bnef$share[j]
        out$climate_share[i] <- sh; out$climate_basis[i] <- "bnef_national_share"
        out$climate[i] <- if (sh >= cc$min_share) "strong" else "weak"
      } else if (!is.na(w_share)) {
        # the World share is the same everywhere: context, not a country reading
        out$climate_share[i] <- w_share; out$climate_basis[i] <- "iea_world_context"
      }
    }
  }
  # enabling technologies take the strongest reading of what they enable in the same country
  for (i in which(tbl$tech %in% names(cc$enabling))) {
    k <- which(tbl$iso3 == tbl$iso3[i] & tbl$tech %in% unlist(cc$enabling[[tbl$tech[i]]]))
    v <- out$climate[k]
    out$climate[i] <- if (any(v %in% "strong")) "strong" else if (any(v %in% "weak")) "weak" else NA_character_
    out$climate_basis[i] <- "enabling"
  }
  out
}

# The priority from the three lens readings. fossil: logical, capped at cfg$fossil_cap when set.
dp_priority <- function(security, demand, climate, fossil, cfg) {
  m <- cbind(security, demand, climate)
  n_strong <- rowSums(m == "strong", na.rm = TRUE)
  n_assessed <- rowSums(!is.na(m))
  rated <- if (isTRUE(cfg$require_need_lens)) !is.na(security) | !is.na(demand) else n_assessed > 0
  p <- ifelse(!rated, "not_assessed",
       ifelse(n_strong >= cfg$high_min, "high", ifelse(n_strong >= cfg$medium_min, "medium", "low")))
  capped <- rep(FALSE, length(p))
  if (!is.null(cfg$fossil_cap)) {
    rank <- c(high = 1, medium = 2, low = 3, not_assessed = 4)
    over <- fossil %in% TRUE & p != "not_assessed" & rank[p] < rank[cfg$fossil_cap]
    p[over] <- cfg$fossil_cap; capped <- over
  }
  data.frame(deploy_priority = p, deploy_strong_n = n_strong, deploy_assessed_n = n_assessed, deploy_fossil_capped = capped,
             stringsAsFactors = FALSE)
}

# Plain-words reason: which lenses are strong, the climate basis, and the fossil cap.
dp_reason <- function(security, demand, climate, basis, capped) {
  vapply(seq_along(security), function(i) {
    s <- c(security = security[i], demand = demand[i], climate = climate[i])
    strong <- names(s)[s %in% "strong"]
    na <- names(s)[is.na(s)]
    txt <- if (length(strong)) paste0("Strong on ", paste(strong, collapse = " and ")) else "No strong lens"
    if (length(na)) txt <- paste0(txt, "; ", paste(na, collapse = " and "), " not assessed")
    if (identical(basis[i], "phase_down")) txt <- paste0(txt, "; a deep-decarbonisation path phases it down")
    if (capped[i]) txt <- paste0(txt, " (capped: fossil)")
    txt
  }, character(1))
}

# The columns the engine carries (scripts/26 -> decision_engine.R). Categorical readings and counts only: the
# climate share and efficiency can be BNEF-derived values and never enter the engine table or its exports.
DP_ENGINE_COLS <- c("deploy_priority", "lens_security", "lens_demand", "lens_climate", "climate_basis", "deploy_strong_n",
                    "deploy_assessed_n", "deploy_fossil_capped", "deploy_priority_reason")

# Join the priority onto a strategic position table (all stages; NA off Deployment). fossil: iso3,
# dnm_fossil_power_share (the deployment-need table). world / bnef: the lens tables (bnef may be NULL).
dp_attach <- function(sp, fossil, bnef, world, cfg) {
  if (!is.null(fossil) && !"dnm_fossil_power_share" %in% names(sp)) {
    f <- fossil[!is.na(fossil$dnm_fossil_power_share), c("iso3", "dnm_fossil_power_share"), drop = FALSE]
    f <- f[!duplicated(f$iso3), , drop = FALSE]
    sp$dnm_fossil_power_share <- f$dnm_fossil_power_share[match(sp$iso3, f$iso3)]
  }
  if (is.null(world)) world <- data.frame(aib_tech = character(0), share = numeric(0))
  b <- dp_build(sp, bnef, world, cfg)
  key_sp <- paste(sp$iso3, sp$tech, sp$supply_chain)
  i <- match(key_sp, paste(b$iso3, b$tech, "Deployment"))
  for (cl in DP_ENGINE_COLS) sp[[cl]] <- b[[cl]][i]
  sp$dnm_fossil_power_share <- NULL
  sp
}

# All Deployment cells of a strategic position table -> one row per cell with the lens readings and priority.
dp_build <- function(sp, bnef, world, cfg) {
  d <- sp[sp$supply_chain == "Deployment", , drop = FALSE]
  sec <- dp_case_lens(d, "security", cfg$case_min_pct)
  dem <- dp_case_lens(d, "demand", cfg$case_min_pct)
  cl <- dp_climate_lens(d, bnef, world, cfg)
  pr <- dp_priority(sec, dem, cl$climate, d$tech %in% cfg$climate$fossil_techs, cfg)
  keep <- intersect(c("iso3", "Country", "tech", "deploy_mode", "deployment_need", "deploy_case", "fence_level"), names(d))
  out <- cbind(d[, keep, drop = FALSE], lens_security = sec, lens_demand = dem, lens_climate = cl$climate, cl[, -1], pr)
  out$deploy_priority_reason <- dp_reason(sec, dem, cl$climate, cl$climate_basis, pr$deploy_fossil_capped)
  rownames(out) <- NULL
  out
}
