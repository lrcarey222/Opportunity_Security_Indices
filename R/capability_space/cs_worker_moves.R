# Industrial Capability Space: worker moves between industries, Output L3 (test A3). Pure helpers (no IO).
# Source: Census CPS Annual Social and Economic Supplement (ASEC) person records, source census_cps_asec.
# Test plan: docs/capability_space/AUTO_SPILLOVER_TEST_PLAN.md, section A3 (supporting test).
#
# Each record holds two industry codes: the longest job held LAST calendar year and the main job NOW (survey
# week). Within one survey year both use the same Census code list, so a move is never created by a change of
# code list. Moves are described, not explained: nothing here identifies why a worker moved.

# --- code lists and crosswalk ---------------------------------------------------------------------------

# Census industry code list used by each ASEC survey year (both industry fields).
cs_wm_scheme <- function(year) {
  year <- as.integer(year)
  ifelse(year <= 2002, "1990", ifelse(year <= 2008, "2002", ifelse(year <= 2013, "2007",
         ifelse(year <= 2019, "2012", "2017"))))
}

# Analysis group -> native Census industry codes, by family of code lists. 'naics' = the 2002 list and its
# 2007/2012/2017 revisions (survey years 2003 on): the groups' NAICS content is unchanged by the revisions
# (3090 became 3095; 3190 and 3290 became 3291; 3360 became 3365). 'sic' = the 1990 list (survey years to 2002).
# In 'sic', code 342 holds batteries and electrical equipment TOGETHER WITH semiconductors and other electronic
# components, so electrical equipment is not separable and has no row: that destination starts in 2003.
cs_wm_crosswalk <- function() {
  r <- function(family, group, codes, content) data.frame(family = family, group = group, code = as.integer(codes),
                                                          content = content, stringsAsFactors = FALSE)
  rbind(
    r("naics", "motor_vehicles", 3570, "NAICS 3361-3363: motor vehicles, bodies and trailers, parts"),
    r("naics", "electrical_equipment", 3490, "NAICS 3351, 3353, 3359: lighting, electrical equipment, batteries, wire, other components (batteries not separable)"),
    r("naics", "aerospace", c(3580, 3590), "NAICS 3364: aircraft and parts; missiles, space vehicles and parts"),
    r("naics", "ordnance", 2970, "NAICS 332992-332995: ammunition, small arms, ordnance"),
    r("naics", "machinery", c(3070, 3080, 3090, 3095, 3170, 3180, 3190, 3290, 3291), "NAICS 333: machinery (industrial robots not separable)"),
    r("naics", "appliances", 3470, "NAICS 3352: household appliances"),
    r("naics", "metals", c(2670, 2680, 2690, 2770, 2780, 2790, 2870, 2880, 2890, 2980, 2990), "NAICS 331, 332 except ordnance"),
    r("naics", "electronics", c(3360, 3365, 3370, 3380, 3390), "NAICS 334: computers, communications, instruments, electronic components"),
    r("naics", "pharmaceuticals", 2190, "NAICS 3254"),
    r("naics", "chemicals_plastics", c(2070, 2090, 2170, 2180, 2270, 2280, 2290, 2370, 2380, 2390), "NAICS 324, 325 except 3254, 326"),
    r("naics", "food", c(1070, 1080, 1090, 1170, 1180, 1190, 1270, 1280, 1290, 1370, 1390), "NAICS 311, 312"),
    r("sic", "motor_vehicles", 351, "SIC 371"),
    r("sic", "aerospace", c(352, 362), "SIC 372, 376"),
    r("sic", "ordnance", 292, "SIC 348"),
    r("sic", "machinery", c(310, 311, 312, 320, 331, 332), "SIC 351-356, 358, 359"),
    r("sic", "appliances", 340, "SIC 363"),
    r("sic", "metals", c(270:291, 300, 301), "SIC 33, 34 except 348"),
    r("sic", "electronics", c(321, 322, 341, 342, 350, 371), "SIC 357, 365-367, 361-362, 364, 369, 381, 382 (includes electrical equipment)"),
    r("sic", "pharmaceuticals", 181, "SIC 283"),
    r("sic", "chemicals_plastics", c(180, 182:212), "SIC 28 except 283, 29, 30"),
    r("sic", "food", c(100:130), "SIC 20, 21"))
}

# Code + survey year -> group. Remaining manufacturing codes are 'other_manufacturing', valid codes outside
# manufacturing 'non_manufacturing', zero or missing NA. Manufacturing: 1070-3990 (naics), 100-392 (sic).
cs_wm_group <- function(code, year) {
  code <- suppressWarnings(as.integer(code))
  fam <- ifelse(as.integer(year) <= 2002, "sic", "naics")
  x <- cs_wm_crosswalk()
  g <- x$group[match(paste(fam, code), paste(x$family, x$code))]
  mfg <- cs_wm_is_mfg(code, year)
  g[is.na(g) & mfg %in% TRUE] <- "other_manufacturing"
  g[is.na(g) & mfg %in% FALSE] <- "non_manufacturing"
  g
}

cs_wm_is_mfg <- function(code, year) {
  code <- suppressWarnings(as.integer(code))
  sic <- rep_len(as.integer(year) <= 2002, length(code))
  out <- ifelse(sic, code >= 100 & code <= 392, code >= 1070 & code <= 3990)
  out[is.na(code) | code <= 0] <- NA
  out
}

# Destinations of the test. role: tested = the plan's three; unrelated = where autos should show nothing;
# split = parts or variants of a tested destination, reported as checks.
cs_wm_destinations <- function() list(
  electrical_equipment = list(groups = "electrical_equipment", role = "tested", label = "Electrical equipment (holds batteries, not separable)"),
  aerospace_defense = list(groups = c("aerospace", "ordnance"), role = "tested", label = "Aerospace and ordnance"),
  machinery = list(groups = "machinery", role = "tested", label = "Machinery (holds robots, not separable)"),
  food = list(groups = "food", role = "unrelated", label = "Food, beverages and tobacco"),
  pharmaceuticals = list(groups = "pharmaceuticals", role = "unrelated", label = "Pharmaceuticals"),
  aerospace_only = list(groups = "aerospace", role = "split", label = "Aerospace only"),
  ordnance_only = list(groups = "ordnance", role = "split", label = "Ordnance only"),
  electrical_and_appliances = list(groups = c("electrical_equipment", "appliances"), role = "split", label = "Electrical equipment and household appliances"),
  any_tested = list(groups = c("electrical_equipment", "aerospace", "ordnance", "machinery"), role = "split", label = "Any of the three tested destinations"))

# --- person records -------------------------------------------------------------------------------------------

# Census API JSON (character matrix, first row = names; a predicate repeats its column) -> data frame.
cs_wm_api_frame <- function(m) {
  if (is.null(dim(m)) || nrow(m) < 2) return(data.frame())
  d <- as.data.frame(m[-1, , drop = FALSE], stringsAsFactors = FALSE)
  names(d) <- m[1, ]
  d[, !duplicated(names(d)), drop = FALSE]
}

# Harmonized records from one survey year. `vars` maps standard names to that year's API variable names
# (NA = field not in that year's file, column kept as NA).
cs_wm_tidy <- function(d, year, vars) {
  num <- function(nm) if (is.na(vars[[nm]])) rep(NA_real_, nrow(d)) else suppressWarnings(as.numeric(d[[vars[[nm]]]]))
  out <- data.frame(year = as.integer(year), stringsAsFactors = FALSE)[rep(1, nrow(d)), , drop = FALSE]
  for (nm in names(vars)) out[[nm]] <- num(nm)
  rownames(out) <- NULL
  out$origin <- cs_wm_group(out$ind_last, year); out$dest <- cs_wm_group(out$ind_now, year)
  out$origin_mfg <- cs_wm_is_mfg(out$ind_last, year); out$dest_mfg <- cs_wm_is_mfg(out$ind_now, year)
  # allocated (hot-deck) values: whole supplement imputed (match flag not 1); last-year industry allocated;
  # current-job block: the industry flag where the file has one (to 2002), else the class-of-worker flag.
  out$alloc_supplement <- !(out$fl_665 %in% 1)
  out$alloc_ind_last <- !(out$flag_ind_last %in% 0)
  out$alloc_ind_now <- ifelse(is.na(out$flag_ind_now), !(out$flag_cow_now %in% 0), !(out$flag_ind_now %in% 0))
  out
}

# Adds the controls and the mover fields. Education and age are bands; a leaver works now under a different
# detailed industry code from last year's longest job.
cs_wm_prepare <- function(d) {
  d$educ <- as.character(cut(d$hga, c(30, 38, 39, 42, 43, 46), labels = c("no_diploma", "high_school", "some_college", "bachelor", "graduate")))
  d$age_band <- as.character(cut(d$age, c(17, 24, 34, 44, 54, 64, Inf), labels = c("18-24", "25-34", "35-44", "45-54", "55-64", "65+")))
  d$female <- as.integer(d$sex == 2)
  d$auto <- as.integer(d$origin == "motor_vehicles")
  d$leaver <- d$ind_last != d$ind_now
  d
}

# --- estimation ------------------------------------------------------------------------------------------------

# Sample for one destination: people whose last-year industry is manufacturing but not the destination itself.
cs_wm_sample <- function(d, dest_groups) {
  s <- d[d$origin_mfg %in% TRUE & !(d$origin %in% dest_groups) & !is.na(d$dest) & d$weight > 0, , drop = FALSE]
  s$y <- as.integer(s$dest %in% dest_groups)
  s
}

# Weighted regression of y on auto with factor controls. model: 'logit' (main), 'poisson' or 'lpm'.
# Returns the ratio of the auto leavers' probability to what the model gives the same auto leavers were they
# from other manufacturing, its 95% interval on the log scale (delta method) and the two-sided p-value.
# Categories of a control with no mover cannot inform a logit or Poisson fit and are dropped (n_dropped).
# Standard errors: clustered by `cluster` when given, else heteroskedasticity-robust.
cs_wm_ratio <- function(s, controls = character(), model = c("logit", "poisson", "lpm"), weighted = TRUE, cluster = NULL) {
  model <- match.arg(model)
  n0 <- nrow(s)
  s <- s[stats::complete.cases(s[, c("y", "auto", "weight", controls), drop = FALSE]), , drop = FALSE]
  if (model != "lpm") repeat {
    n1 <- nrow(s)
    for (v in controls) { ev <- tapply(s$y, s[[v]], sum); s <- s[s[[v]] %in% names(ev)[ev > 0], , drop = FALSE] }
    if (nrow(s) == n1 || !nrow(s)) break
  }
  a <- s$auto == 1
  out <- data.frame(n = nrow(s), n_auto = sum(a), movers = sum(s$y), movers_auto = sum(s$y[a]), n_dropped = n0 - nrow(s),
                    rate_auto = NA_real_, rate_counterfactual = NA_real_, ratio = NA_real_, lo = NA_real_, hi = NA_real_,
                    se_log = NA_real_, p = NA_real_)
  if (!nrow(s) || out$movers_auto == 0 || out$movers == out$movers_auto || !any(!a)) return(out)
  w <- if (weighted) s$weight / mean(s$weight) else rep(1, nrow(s))
  X <- cbind(`(Intercept)` = 1, auto = s$auto)
  for (v in controls) {
    f <- factor(s[[v]])
    if (nlevels(f) > 1) X <- cbind(X, stats::model.matrix(~f)[, -1, drop = FALSE])
  }
  fit <- cs_wm_fit(X, s$y, w, model)
  if (is.null(fit)) return(out)
  X <- fit$X; b <- fit$b; mu <- fit$mu
  dmu <- function(eta) switch(model, logit = stats::dlogis(eta), poisson = exp(eta), lpm = rep(1, length(eta)))
  inv <- function(eta) switch(model, logit = stats::plogis(eta), poisson = exp(eta), lpm = eta)
  bread <- solve(crossprod(X * sqrt(w * dmu(drop(X %*% b)))))
  U <- X * (w * (s$y - mu))                         # canonical links: score = w * residual
  g <- if (is.null(cluster)) seq_len(nrow(s)) else s[[cluster]]
  U <- rowsum(U, g); G <- nrow(U)
  V <- bread %*% crossprod(U) %*% bread * G / (G - 1)
  # auto leavers as they are (1) and with auto = 0 (0)
  X1 <- X[a, , drop = FALSE]; X0 <- X1; X0[, "auto"] <- 0; wa <- w[a] / sum(w[a])
  e1 <- drop(X1 %*% b); e0 <- drop(X0 %*% b)
  r1 <- sum(wa * inv(e1)); r0 <- sum(wa * inv(e0))
  out$rate_auto <- r1; out$rate_counterfactual <- r0
  if (r0 <= 0) return(out)
  grad <- colSums(X1 * wa * dmu(e1)) / r1 - colSums(X0 * wa * dmu(e0)) / r0
  se <- sqrt(drop(t(grad) %*% V %*% grad)); lr <- log(r1 / r0)
  out$ratio <- exp(lr); out$lo <- exp(lr - 1.96 * se); out$hi <- exp(lr + 1.96 * se); out$se_log <- se
  out$p <- 2 * stats::pnorm(-abs(lr / se))
  out
}

# Weighted fit by iteratively reweighted least squares on the normal equations (same estimates as stats::glm.fit,
# which is too heavy for ~180,000 rows). Collinear columns are dropped. NULL when it does not converge.
cs_wm_fit <- function(X, y, w, model, tol = 1e-9, maxit = 100) {
  C <- crossprod(X * sqrt(w)); sc <- 1 / sqrt(diag(C)); ch <- suppressWarnings(chol(C * tcrossprod(sc), pivot = TRUE, tol = 1e-9))
  X <- X[, sort(attr(ch, "pivot")[seq_len(attr(ch, "rank"))]), drop = FALSE]
  if (model == "lpm") {
    b <- drop(solve(crossprod(X * sqrt(w)), crossprod(X, w * y)))
    return(list(X = X, b = b, mu = drop(X %*% b)))
  }
  inv <- if (model == "logit") stats::plogis else exp
  dinv <- if (model == "logit") stats::dlogis else exp
  dev <- function(mu) if (model == "logit") -2 * sum(w * (y * log(mu) + (1 - y) * log1p(-mu))) else -2 * sum(w * (y * log(mu) - mu))
  b <- c(if (model == "logit") stats::qlogis(sum(w * y) / sum(w)) else log(sum(w * y) / sum(w)), rep(0, ncol(X) - 1))
  if (colnames(X)[1] != "(Intercept)") return(NULL)
  old <- Inf
  for (i in seq_len(maxit)) {
    eta <- drop(X %*% b); mu <- inv(eta); W <- w * dinv(eta)
    step <- tryCatch(drop(solve(crossprod(X * sqrt(W)), crossprod(X, w * (y - mu)))), error = function(e) NULL)
    if (is.null(step)) return(NULL)
    h <- 1
    repeat { nb <- b + h * step; d <- dev(inv(drop(X %*% nb))); if (is.finite(d) && d <= dev(mu) + 1e-8 || h < 1e-4) break; h <- h / 2 }
    b <- nb
    if (is.finite(old) && abs(old - d) / (abs(d) + 0.1) < tol) return(list(X = X, b = b, mu = inv(drop(X %*% b))))
    old <- d
  }
  NULL
}

# The interval rule of the plan ("How results are read"). Its other conditions (windows, rank among origins,
# unrelated fields) are reported beside it, never folded in. thin: fewer than `min_movers` actual auto movers.
cs_wm_reading <- function(ratio, lo, hi) {
  ifelse(is.na(ratio) | is.na(lo), "cannot tell: not estimable",
  ifelse(lo > 1 & ratio >= 1.25, "interval above 1 and ratio at least 1.25",
  ifelse(hi < 1, "interval entirely below 1",
  ifelse(lo <= 1 & hi >= 1 & hi < 1.25, "no difference: interval includes 1 and rules out 1.25",
         "cannot tell"))))
}

# Smallest true ratio the design detects with 80% power at 5% two-sided, from the standard error of the log
# ratio (normal approximation; the standard error is taken as fixed).
cs_wm_mde <- function(se_log) exp((stats::qnorm(0.975) + stats::qnorm(0.8)) * se_log)

# --- counts ---------------------------------------------------------------------------------------------------------

# Leavers under the broader definition: the subsector changes too (the file's detailed-industry recode, with motor
# vehicles, aerospace, ordnance, electrical equipment and appliances kept apart). Survey years from 2003 only.
cs_wm_subsector_leaver <- function(d) {
  own <- c("motor_vehicles", "aerospace", "ordnance", "electrical_equipment", "appliances")
  k <- function(group, dtind) ifelse(group %in% own, group, paste0("dtind_", dtind))
  d$leaver & k(d$origin, d$dtind_last) != k(d$dest, d$dtind_now)
}

# Movers by origin and destination group: actual records (n) and weighted persons per survey year.
cs_wm_moves <- function(d, label) {
  n_years <- length(unique(d$year))
  tot <- function(z, by) stats::aggregate(list(n = rep(1L, nrow(z)), persons = z$weight), by, sum)
  workers <- tot(d, list(origin = d$origin)); l <- d[d$leaver %in% TRUE, ]
  leavers <- tot(l, list(origin = l$origin)); cells <- tot(l, list(origin = l$origin, destination = l$dest))
  full <- expand.grid(origin = sort(unique(d$origin)), destination = sort(unique(l$dest)), stringsAsFactors = FALSE)
  o <- merge(full, cells, all.x = TRUE)
  o$n[is.na(o$n)] <- 0L; o$persons[is.na(o$persons)] <- 0        # a true zero: no such mover in the sample
  i <- match(o$origin, leavers$origin); j <- match(o$origin, workers$origin)
  data.frame(sample = label, years = paste(range(d$year), collapse = "-"), origin = o$origin, destination = o$destination,
             movers_n = o$n, movers_weighted_per_year = o$persons / n_years,
             origin_leavers_n = leavers$n[i], origin_leavers_weighted_per_year = leavers$persons[i] / n_years,
             origin_workers_n = workers$n[j], origin_workers_weighted_per_year = workers$persons[j] / n_years,
             share_of_leavers_weighted = o$persons / leavers$persons[i], stringsAsFactors = FALSE)
}
