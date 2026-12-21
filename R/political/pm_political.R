# Political profile of a battery portfolio (pure; no IO). Reporting only: nothing here feeds the optimiser.
# Method: docs/portfolio/POLITICAL_PROFILE.md. Three views by state and congressional district:
#   who gains    jobs, investment and federal dollars of the US plants a portfolio funds, sited by a rule
#   who pays     tariff buyer cost, by where EVs and storage are bought
#   who is exposed  EV assembly value lost in a cutoff, by where EVs are assembled
# plus breadth and durability measures (states, districts, Senate delegations, party of the member, concentration).

# Portfolio capability -> plant-pipeline stage and chemistry (research/pipeline_plants.csv: stage, chem_group).
pol_cap_stage <- function() {
  data.frame(capability_id = c("US_CELLS_NMC", "US_CELLS_LFP", "US_CAM_NMC", "US_CAM_LFP", "US_GRAPHITE", "US_LI_CHEM", "US_PCAM"),
             stage = c("cells", "cells", "cam", "cam", "anode", "lithium", "pcam"),
             chem = c("nmc", "lfp", "nmc", "lfp", NA, NA, NA), stringsAsFactors = FALSE)
}

# Where new capacity of one capability would go, as shares over (state, district).
#   sites: data.frame(stage, chem, state, district, weight) for existing and pipeline plants (weight = expected output or 1).
#   rule:  "cluster"      in proportion to existing/pipeline weight (new plants follow today's clusters) [central]
#          "spread"       equally over every district with a plant of the stage
#          "concentrated" all in the district with the most weight
# Chemistry narrows the sites when any match; otherwise all sites of the stage are used. Falls back to all sites of any
# stage when the stage has none. district may be NA (site known only to the state).
pol_site_shares <- function(sites, capability_id, rule = c("cluster", "spread", "concentrated")) {
  rule <- match.arg(rule)
  cs <- pol_cap_stage(); k <- match(capability_id, cs$capability_id)
  if (is.na(k)) stop("unknown capability: ", capability_id)
  s <- sites[sites$stage == cs$stage[k], , drop = FALSE]
  if (!is.na(cs$chem[k]) && any(!is.na(s$chem) & s$chem == cs$chem[k])) s <- s[!is.na(s$chem) & s$chem == cs$chem[k], , drop = FALSE]
  if (!nrow(s)) s <- sites
  s$weight[is.na(s$weight) | s$weight < 0] <- 0
  if (sum(s$weight) <= 0) s$weight <- 1
  key <- paste(s$state, s$district, sep = "|")
  g <- stats::aggregate(list(weight = s$weight), list(key = key), sum)
  g$state <- sub("\\|.*$", "", g$key); d <- sub("^[^|]*\\|", "", g$key); g$district <- ifelse(d == "NA", NA_character_, d)
  g$share <- switch(rule,
    cluster = g$weight / sum(g$weight),
    spread = rep(1 / nrow(g), nrow(g)),
    concentrated = as.numeric(seq_len(nrow(g)) == which.max(g$weight)))
  g[g$share > 0, c("state", "district", "share")]
}

# Who gains: allocate the US-located rows of a solved portfolio (portfolio_<scenario>.csv) to sites.
# Rows count when delivery is "domestic" and they cost money or create jobs (committed pipeline additions at zero cost are
# not policy-induced). Other rows (allied offtake, partner plants, stockpiles) go to a single "abroad/national" row.
pol_allocate_gains <- function(portfolio, sites, rule = "cluster") {
  if (is.null(portfolio) || !nrow(portfolio)) return(data.frame(state = character(0), district = character(0), jobs = numeric(0), investment = numeric(0), fiscal_pv = numeric(0)))
  num <- function(x) { x <- suppressWarnings(as.numeric(x)); x[is.na(x)] <- 0; x }
  p <- portfolio; for (v in c("jobs", "investment", "fiscal_pv")) p[[v]] <- num(p[[v]])
  dom <- p$delivery == "domestic" & (p$fiscal_pv > 0 | p$jobs > 0) & p$capability_id %in% pol_cap_stage()$capability_id
  rows <- lapply(which(dom), function(i) {
    sh <- pol_site_shares(sites, p$capability_id[i], rule)
    data.frame(state = sh$state, district = sh$district, jobs = p$jobs[i] * sh$share, investment = p$investment[i] * sh$share,
               fiscal_pv = p$fiscal_pv[i] * sh$share, stringsAsFactors = FALSE)
  })
  other <- p[!dom & (p$fiscal_pv > 0 | p$jobs > 0), , drop = FALSE]
  if (nrow(other)) rows[[length(rows) + 1]] <- data.frame(state = "abroad/national", district = NA_character_, jobs = sum(other$jobs),
                                                          investment = sum(other$investment), fiscal_pv = sum(other$fiscal_pv))
  if (!length(rows)) return(data.frame(state = character(0), district = character(0), jobs = numeric(0), investment = numeric(0), fiscal_pv = numeric(0)))
  out <- do.call(rbind, rows)
  key <- paste(out$state, out$district, sep = "|")
  g <- stats::aggregate(out[, c("jobs", "investment", "fiscal_pv")], list(key = key), sum)
  g$state <- sub("\\|.*$", "", g$key); d <- sub("^[^|]*\\|", "", g$key); g$district <- ifelse(d == "NA", NA_character_, d)
  g[order(-g$investment), c("state", "district", "jobs", "investment", "fiscal_pv")]
}

# Allocate a national total to states by a share column of state_allocation (shares renormalised to 1).
pol_allocate_states <- function(total, alloc, share_col) {
  sh <- suppressWarnings(as.numeric(alloc[[share_col]])); sh[is.na(sh)] <- 0
  if (sum(sh) <= 0) stop("share column ", share_col, " sums to zero")
  data.frame(state = alloc$state, value = total * sh / sum(sh), stringsAsFactors = FALSE)
}

# Who pays: tariff buyer cost by state, split by segment (EV buyers by ev_share, storage buyers by storage_share).
pol_who_pays <- function(buyer_cost_ev, buyer_cost_storage, alloc) {
  e <- pol_allocate_states(pm_num0_pol(buyer_cost_ev), alloc, "ev_share"); s <- pol_allocate_states(pm_num0_pol(buyer_cost_storage), alloc, "storage_share")
  data.frame(state = e$state, buyer_cost_ev = e$value, buyer_cost_storage = s$value, buyer_cost = e$value + s$value, stringsAsFactors = FALSE)
}

pm_num0_pol <- function(x) { x <- suppressWarnings(as.numeric(x)); if (!length(x) || is.na(x[1])) 0 else x[1] }

# Who is exposed: EV value and vehicles lost in a cutoff, by state (ev_production_share) and, where the assembly plant
# districts are known, by district in proportion to plant output within the state.
pol_exposure <- function(value_lost, vehicles_lost, alloc, ev_plants = NULL) {
  v <- pol_allocate_states(pm_num0_pol(value_lost), alloc, "ev_production_share")
  n <- pol_allocate_states(pm_num0_pol(vehicles_lost), alloc, "ev_production_share")
  st <- data.frame(state = v$state, district = NA_character_, value_lost = v$value, vehicles_lost = n$value, stringsAsFactors = FALSE)
  st <- st[st$value_lost > 0 | st$vehicles_lost > 0, , drop = FALSE]
  if (is.null(ev_plants) || !nrow(ev_plants) || !nrow(st)) return(st)
  out <- lapply(seq_len(nrow(st)), function(i) {
    pl <- ev_plants[ev_plants$state == st$state[i] & !is.na(ev_plants$district), , drop = FALSE]
    w <- suppressWarnings(as.numeric(pl$ev_output_units)); w[is.na(w)] <- 0
    if (!nrow(pl) || sum(w) <= 0) return(st[i, ])
    g <- stats::aggregate(list(w = w), list(district = pl$district), sum)
    data.frame(state = st$state[i], district = g$district, value_lost = st$value_lost[i] * g$w / sum(g$w),
               vehicles_lost = st$vehicles_lost[i] * g$w / sum(g$w), stringsAsFactors = FALSE)
  })
  do.call(rbind, out)
}

# Breadth and durability of the gains. districts: data.frame(state, district, party) (party of the member: D/R/I/vacant);
# states: data.frame(state, senators_d, senators_r, senators_i). Investment shares by party use only rows sited to a district.
pol_breadth <- function(gains, districts, states) {
  g <- gains[gains$state != "abroad/national", , drop = FALSE]
  na <- function() list(n_states = 0, n_districts = 0, hhi_state_investment = NA_real_, top_state = NA_character_, top_state_share = NA_real_,
                        investment_share_r_districts = NA_real_, investment_share_d_districts = NA_real_, investment_share_other_districts = NA_real_,
                        investment_unsited_share = NA_real_,
                        senators_d = 0, senators_r = 0, senators_i = 0)
  if (!nrow(g) || sum(g$investment) <= 0) return(as.data.frame(na()))
  bys <- stats::aggregate(list(inv = g$investment), list(state = g$state), sum); sh <- bys$inv / sum(bys$inv)
  gd <- g[!is.na(g$district), , drop = FALSE]
  pty <- districts$party[match(paste(gd$state, gd$district), paste(districts$state, districts$district))]
  tot <- sum(g$investment)
  ss <- states[states$state %in% bys$state, , drop = FALSE]
  data.frame(n_states = nrow(bys), n_districts = length(unique(paste(gd$state, gd$district))),
             hhi_state_investment = sum(sh^2), top_state = bys$state[which.max(sh)], top_state_share = max(sh),
             investment_share_r_districts = sum(gd$investment[!is.na(pty) & pty == "R"]) / tot,
             investment_share_d_districts = sum(gd$investment[!is.na(pty) & pty == "D"]) / tot,
             investment_share_other_districts = sum(gd$investment[is.na(pty) | !pty %in% c("R", "D")]) / tot,   # independent, vacant
             investment_unsited_share = sum(g$investment[is.na(g$district)]) / tot,
             senators_d = sum(ss$senators_d), senators_r = sum(ss$senators_r), senators_i = sum(ss$senators_i), stringsAsFactors = FALSE)
}
