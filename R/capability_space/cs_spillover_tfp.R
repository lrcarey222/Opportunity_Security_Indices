# Industrial Capability Space: industry productivity and R&D stocks of linked industries, Output L6 (test B3).
# Pure helpers (no IO). Test plan: docs/capability_space/AUTO_SPILLOVER_TEST_PLAN.md, section B3 (supporting test).
#
# Model:  h-year change in ln TFP(i, t) = industry effect + year effect + b * own R&D stock growth
#                                         + sum over sources s of c_s * w(i, s) * R&D stock growth(s) + error
# w(i, s) is a link weight fixed before the sample period. Each source has ONE national R&D series, so the number of
# independent shocks behind any c_s is small however many industries and years are in the panel.

# --- acquisition helpers ------------------------------------------------------------------------------------

# BLS Industry Productivity series id: prefix IP, not seasonally adjusted (U), sector E, area N, then the industry
# code padded with underscores to six characters, measure M00 (total factor productivity), duration 0 (index).
cs_tfp_bls_id <- function(naics) {
  naics <- as.character(naics)
  if (any(!grepl("^[0-9]{2,6}$", naics))) stop("NAICS codes must have 2 to 6 digits")
  paste0("IPUEN", naics, strrep("_", 6L - nchar(naics)), "M000000000")
}

# BLS API v2 response (jsonlite::fromJSON(simplifyVector = FALSE)) -> list(data, catalog). Annual rows only (A01).
cs_tfp_parse_api <- function(resp) {
  s <- resp$Results$series
  naics <- function(id) gsub("_", "", substr(id, 6, 11))
  dat <- do.call(rbind, lapply(s, function(z) if (length(z$data)) data.frame(
    series_id = z$seriesID, naics = naics(z$seriesID), year = vapply(z$data, function(v) as.integer(v$year), 1L),
    period = vapply(z$data, function(v) v$period, ""),
    value = suppressWarnings(vapply(z$data, function(v) as.numeric(v$value), 1)), stringsAsFactors = FALSE)))
  cat <- do.call(rbind, lapply(s, function(z) if (!is.null(z$catalog)) data.frame(
    series_id = z$seriesID, naics = naics(z$seriesID), title = z$catalog$series_title,
    measure = z$catalog$measure_data_type, industry = z$catalog$commerce_industry, stringsAsFactors = FALSE)))
  if (!is.null(dat)) dat <- dat[dat$period == "A01", c("series_id", "naics", "year", "value")]
  list(data = dat, catalog = cat)
}

# Does the catalog title say what the id was meant to be?
cs_tfp_title_ok <- function(title, naics) {
  grepl("^Annual total factor productivity \\(index", title) &
    mapply(function(t, n) grepl(paste0("NAICS ", n, ","), t, fixed = TRUE), title, naics, USE.NAMES = FALSE)
}

# BEA NIPA Table 5.6.4 (price indexes, 2017=100), R&D block, same line structure as Table 5.6.5.
cs_tfp_parse_price <- function(data) {
  d <- as.data.frame(data, stringsAsFactors = FALSE)
  d$LineNumber <- as.integer(d$LineNumber)
  a <- unique(d$LineNumber[d$LineDescription == "Research and development"])
  b <- unique(d$LineNumber[grepl("^Entertainment, literary, and artistic originals", d$LineDescription)])
  if (length(a) != 1 || length(b) != 1 || b <= a) stop("T50604: cannot locate the R&D block")
  d <- d[d$LineNumber >= a & d$LineNumber < b, ]
  if (!all(grepl("Price Index", d$METRIC_NAME))) stop("T50604: expected price indexes")
  out <- data.frame(line_number = d$LineNumber, line_description = d$LineDescription, year = as.integer(d$TimePeriod),
                    price_index = suppressWarnings(as.numeric(gsub(",", "", d$DataValue))), stringsAsFactors = FALSE)
  if (anyDuplicated(out[, c("line_number", "year")])) stop("T50604: duplicate line x year rows")
  out[order(out$line_number, out$year), ]
}

# --- R&D stocks ---------------------------------------------------------------------------------------------

CS_TFP_AUTOS <- "autos"

# BEA R&D line -> source industry. 'fine' = seven sources (detail I-O and patent links); 'broad' = five sources, what
# the summary I-O tables can tell apart.
cs_tfp_sources <- function() data.frame(
  line_description = c("Pharmaceutical and medicine manufacturing",
                       "Chemical manufacturing, excluding pharmaceutical and medicine",
                       "Semiconductor and other electronic component manufacturing",
                       "Other computer and electronic product manufacturing",
                       "Motor vehicles, bodies and trailers, and parts manufacturing",
                       "Aerospace products and parts manufacturing", "Other manufacturing", "Nonmanufacturing"),
  fine = c("pharma", "chemicals", "semiconductors", "computers_electronics", "autos", "aerospace", "other_mfg", "nonmfg"),
  broad = c("chemicals_pharma", "chemicals_pharma", "electronics", "electronics", "autos", "aerospace", "other_mfg", "nonmfg"),
  stringsAsFactors = FALSE)

# Stock at the end of each year by perpetual inventory; first stock = I0 (1 + g) / (g + delta), its steady-state value, g = growth of the first ten years.
cs_tfp_stock <- function(year, real, delta) {
  o <- order(year); year <- year[o]; real <- real[o]
  if (any(diff(year) != 1) || anyNA(real)) stop("investment series must be complete and consecutive")
  g <- max((real[11] / real[1])^(1 / 10) - 1, 0)
  k <- numeric(length(real)); k[1] <- real[1] * (1 + g) / (g + delta)
  for (i in seq_along(real)[-1]) k[i] <- (1 - delta) * k[i - 1] + real[i]
  data.frame(year = year, stock = k, net_investment = c(NA, diff(k)))
}

# Real R&D stocks by source. rd: line_description, year, value (USD million); price: line_description, year, price_index.
cs_tfp_rd_stocks <- function(rd, price, level = c("fine", "broad"), delta = 0.15, from = 1959) {
  level <- match.arg(level)
  m <- merge(rd[rd$year >= from, c("line_description", "year", "value")],
             price[, c("line_description", "year", "price_index")], by = c("line_description", "year"))
  s <- cs_tfp_sources(); m$source <- s[[level]][match(m$line_description, s$line_description)]
  m <- m[!is.na(m$source), ]; m$real <- 100 * m$value / m$price_index
  r <- stats::aggregate(cbind(value, real) ~ source + year, m, sum)
  out <- do.call(rbind, lapply(split(r, r$source), function(z) {
    z <- z[order(z$year), ]
    cbind(source = z$source[1], cs_tfp_stock(z$year, z$real, delta), price = 100 * z$value / z$real, stringsAsFactors = FALSE)
  }))
  rownames(out) <- NULL
  out
}

# --- recipients and links -------------------------------------------------------------------------------------

# 4-digit industry -> summary I-O group and own R&D line (fine and broad source it belongs to).
cs_tfp_recipients <- function(naics) {
  n <- as.character(naics); p3 <- substr(n, 1, 3)
  io <- ifelse(n %in% c("3361", "3362", "3363"), "3361MV", ifelse(p3 == "336", "3364OT",
        ifelse(p3 %in% c("311", "312"), "311FT", ifelse(p3 %in% c("313", "314"), "313TT",
        ifelse(p3 %in% c("315", "316"), "315AL", p3)))))
  fine <- ifelse(n == "3254", "pharma", ifelse(p3 == "325", "chemicals", ifelse(n == "3344", "semiconductors",
          ifelse(p3 == "334", "computers_electronics", ifelse(io == "3361MV", "autos",
          ifelse(n == "3364", "aerospace", "other_mfg"))))))
  s <- cs_tfp_sources()
  data.frame(naics = n, io_group = io, own_fine = fine, own_broad = s$broad[match(fine, s$fine)], stringsAsFactors = FALSE)
}

.cs_tfp_mfg_groups <- c("321", "327", "331", "332", "333", "334", "335", "3361MV", "3364OT", "337", "339", "311FT", "313TT",
                        "315AL", "322", "323", "324", "325", "326")

# Link weights from the summary Use table: naics x broad source. 'supplier': purchases of source's products per dollar
# of recipient's output. 'customer': share of the recipient group's product sold to the source industry. The
# recipient's own I-O group is always 0 (own R&D is a separate term). '...' cells (not shown by BEA) count as 0 and
# are counted in attribute 'not_shown'.
cs_tfp_weights_summary <- function(use, rec, year = 1997, link = c("supplier", "customer"), imports = NULL) {
  link <- match.arg(link)
  u <- use[use$year == year, ]
  val <- function(tab, r, c) tab$value[match(paste(r, c), paste(tab$row_code, tab$col_code))]
  src <- list(chemicals_pharma = "325", electronics = "334", autos = "3361MV", aerospace = "3364OT",
              other_mfg = setdiff(.cs_tfp_mfg_groups, c("325", "334", "3361MV", "3364OT")),
              nonmfg = setdiff(unique(u$row_code), c(.cs_tfp_mfg_groups, "Used", "Other", grep("^[TV]0", unique(u$row_code), value = TRUE))))
  groups <- unique(rec$io_group); ns <- 0L
  w <- sapply(names(src), function(nm) vapply(groups, function(g) {
    cc <- setdiff(src[[nm]], g); if (!length(cc)) return(0)
    x <- if (link == "supplier") val(u, cc, g) else val(u, g, cc)
    if (nm != "nonmfg") ns <<- ns + sum(is.na(x))
    x[is.na(x)] <- 0
    if (!is.null(imports)) { m <- val(imports[imports$year == year, ], cc, g); m[is.na(m)] <- 0; x <- pmax(x - m, 0) }
    sum(x) / (if (link == "supplier") val(u, "T008", g) else val(u, g, "T007"))
  }, 1))
  w <- w[match(rec$io_group, groups), , drop = FALSE]; rownames(w) <- rec$naics
  attr(w, "not_shown") <- ns
  w
}

# Detail I-O code -> 4-digit industry (3-digit when BEA does not split it, e.g. 315000).
cs_tfp_detail_naics <- function(code) ifelse(grepl("^3[0-9]{2}000$", code), substr(code, 1, 3), substr(code, 1, 4))

# Link weights from the detail Use table (benchmark year): naics x fine source, purchases per dollar of output.
cs_tfp_weights_detail <- function(use, rec, year = 2007) {
  u <- use[use$year == year & grepl("^3", use$col_code), ]
  u$buyer <- cs_tfp_detail_naics(u$col_code)
  out <- stats::aggregate(value ~ buyer, u[u$row_code == "T008", ], sum)
  b <- u[grepl("^3", u$row_code) & !is.na(u$value), ]
  b$seller <- cs_tfp_detail_naics(b$row_code)
  b$source <- cs_tfp_recipients(ifelse(nchar(b$seller) == 3, paste0(b$seller, "1"), b$seller))$own_fine
  src <- setdiff(cs_tfp_sources()$fine, "nonmfg")
  bu <- ifelse(rec$naics %in% out$buyer, rec$naics, substr(rec$naics, 1, 3))
  w <- t(vapply(bu, function(n) { z <- b[b$buyer == n & b$seller != n, ]
    vapply(src, function(s) sum(z$value[z$source == s]), 1) / out$value[match(n, out$buyer)] }, numeric(length(src))))
  dimnames(w) <- list(rec$naics, src)
  w
}

# Primary CPC subclass -> 4-digit industry, for industries whose products have clear subclasses. A judgement table made
# for this check (no official CPC-NAICS table is used); industries without a row are left out, not guessed.
cs_tfp_cpc_naics <- function() {
  m <- c("3111" = "A23K", "3113" = "A23G", "3114" = "A23B", "3115" = "A23C", "3116" = "A22C A22B", "3118" = "A21D",
         "3121" = "C12G C12C", "3122" = "A24B A24D A24F", "3132" = "D03D D04B D04H", "3133" = "D06M D06N D06P",
         "3162" = "A43B", "3221" = "D21C D21F D21H", "3222" = "B65D B31B", "3231" = "B41M", "3241" = "C10G C10L C10M",
         "3251" = "C01B C01G C07C C08F", "3253" = "A01N C05G", "3254" = "A61K A61P C07D C07K", "3255" = "C09D C09J",
         "3256" = "C11D A61Q", "3259" = "C09K", "3261" = "B32B C08J", "3262" = "B60C C08L", "3272" = "C03B C03C",
         "3273" = "C04B", "3311" = "C21C C21D C22C", "3315" = "B22D B22C", "3321" = "B21J B21K B21D",
         "3322" = "B25B B25F B26B", "3323" = "E04B E04C E06B", "3324" = "F17C F22B", "3325" = "E05B E05D",
         "3327" = "F16B", "3328" = "C23C C25D B05D", "3329" = "F16K F16L F41A F42B", "3331" = "A01B A01D E02F E21B",
         "3332" = "B29C B41F", "3333" = "G03B G03G", "3334" = "F24F F25B", "3335" = "B23B B23K B23Q B24B",
         "3336" = "F01D F02C F03D", "3339" = "B65G B66B B66C F04B F04D", "3341" = "G06F G11B", "3342" = "H04B H04L H04M H04W",
         "3343" = "H04R", "3344" = "H01L H05K", "3345" = "G01N G01R G01S G05B", "3351" = "F21V H05B", "3352" = "A47J D06F A47L",
         "3353" = "H02K H02P H01F H01H", "3359" = "H01M H01B H01R",
         "3361" = "B60G B60J B60K B60N B60R B60T B60W B62D F01L F01N F02B F02D F02F F02M F02N F02P F16H",
         "3364" = "B64C B64D B64F B64G", "3365" = "B61D B61F B61L", "3366" = "B63B B63H", "3369" = "B62K B62M B62J",
         "3371" = "A47B A47C", "3391" = "A61B A61F A61M A61C", "3399" = "A63B A63F A63H A44B")
  s <- strsplit(m, " ", fixed = TRUE)
  data.frame(naics = rep(names(s), lengths(s)), subclass = unlist(s, use.names = FALSE), stringsAsFactors = FALSE)
}

# Technology-closeness weights from pre-period citations between CPC subclasses (citing, cited, n): share of the
# recipient's citations going to each source's subclasses, its own subclasses left out of numerator and denominator.
cs_tfp_weights_tech <- function(cites, rec, min_cites = 500) {
  x <- cs_tfp_cpc_naics(); src <- setdiff(cs_tfp_sources()$fine, "nonmfg")
  x$source <- cs_tfp_recipients(x$naics)$own_fine
  w <- t(vapply(rec$naics, function(n) {
    own <- x$subclass[x$naics == n]
    z <- cites[cites$citing %in% own & !cites$cited %in% own, ]
    if (!length(own) || sum(z$n) < min_cites) return(rep(NA_real_, length(src)))
    vapply(src, function(s) sum(z$n[z$cited %in% x$subclass[x$source == s]]), 1) / sum(z$n)
  }, numeric(length(src))))
  dimnames(w) <- list(rec$naics, src)
  w
}

# --- panel and estimation ------------------------------------------------------------------------------------

# Panel of h-year changes. tfp: naics, year, value. stocks: cs_tfp_rd_stocks(). w: naics x source matrix.
# R&D growth is of the stock at the end of year t - lag. form 'growth': w * change in ln stock;
# 'return': w * net R&D investment / output of the source (sum over the h years), so c_s is a gross rate of return.
cs_tfp_panel <- function(tfp, stocks, w, rec, years, h = 1L, lag = 1L, overlap = TRUE, own = c("own_fine", "own_broad"),
                         own_stocks = stocks, form = c("growth", "return"), intensity = NULL) {
  form <- match.arg(form); own <- match.arg(own)
  lnR <- function(st, s, y) { k <- match(paste(s, y), paste(st$source, st$year)); log(st$stock[k]) }
  gs <- function(st, s, y) lnR(st, s, y - lag) - lnR(st, s, y - lag - h)
  ends <- seq(max(years), min(years) + h - 1L, by = if (overlap) -1L else -h)
  d <- expand.grid(naics = rec$naics, year = sort(ends), stringsAsFactors = FALSE)
  v <- function(n, y) log(tfp$value[match(paste(n, y), paste(tfp$naics, tfp$year))])
  d$y <- 100 * (v(d$naics, d$year) - v(d$naics, d$year - h))
  k <- match(d$naics, rec$naics)
  d$io_group <- rec$io_group[k]
  d$own <- 100 * gs(own_stocks, rec[[own]][k], d$year)
  for (s in colnames(w)) {
    shock <- if (form == "growth") 100 * gs(stocks, s, d$year) else
      100 * rowSums(vapply(seq_len(h) - 1L, function(j) intensity$value[match(paste(s, d$year - lag - j), paste(intensity$source, intensity$year))],
                           numeric(nrow(d))))
    d[[paste0("p_", s)]] <- w[d$naics, s] * shock
    d[[paste0("g_", s)]] <- shock
  }
  d[stats::complete.cases(d), ]
}

# Two-way within transformation of a balanced or unbalanced panel (alternating projections).
cs_tfp_within <- function(M, i, t, tol = 1e-10) {
  M <- as.matrix(M); i <- factor(i); t <- factor(t); ni <- as.vector(table(i)); nt <- as.vector(table(t))
  for (it in 1:500) {
    M0 <- M
    M <- M - (rowsum(M, i) / ni)[as.integer(i), , drop = FALSE]
    M <- M - (rowsum(M, t) / nt)[as.integer(t), , drop = FALSE]
    if (max(abs(M - M0)) < tol) break
  }
  M
}

# OLS with cluster-robust variance, one- or two-way (V_a + V_b - V_ab), small-sample factor G/(G-1) with the smallest
# G, t distribution with min(G) - 1 degrees of freedom. A negative two-way variance falls back to the larger one-way.
cs_tfp_vcov <- function(X, e, a, b = NULL) {
  B <- solve(crossprod(X))
  meat <- function(g) { S <- rowsum(X * e, g); B %*% crossprod(S) %*% B }
  Ga <- length(unique(a)); G <- Ga; V <- Va <- meat(a)
  if (!is.null(b)) {
    G <- min(Ga, length(unique(b))); Vb <- meat(b); V <- Va + Vb - meat(paste(a, b))
    bad <- diag(V) <= 0 | min(eigen((V + t(V)) / 2, only.values = TRUE)$values) <= 0
    if (any(bad)) { V <- if (sum(diag(Va)) > sum(diag(Vb))) Va else Vb }
  }
  list(V = V * G / (G - 1), df = G - 1)
}

# Newey-West on the by-year sums of scores (Driscoll-Kraay), `lags` years.
cs_tfp_vcov_dk <- function(X, e, t, lags = 3L) {
  B <- solve(crossprod(X)); S <- rowsum(X * e, t); S <- S[order(as.numeric(rownames(S))), , drop = FALSE]; Tn <- nrow(S)
  M <- crossprod(S)
  for (l in seq_len(min(lags, Tn - 1L))) { G <- crossprod(S[-seq_len(l), , drop = FALSE], S[seq_len(Tn - l), , drop = FALSE])
    M <- M + (1 - l / (lags + 1)) * (G + t(G)) }
  list(V = B %*% M %*% B * Tn / (Tn - 1), df = Tn - 1)
}

cs_tfp_mde <- function(se, df, power = 0.8, alpha = 0.05) (stats::qt(1 - alpha / 2, df) + stats::qt(power, df)) * se

# Fit one specification. Returns list(coef = tidy rows, internals). `contrast`: sources averaged for the autos contrast.
cs_tfp_fit <- function(d, sources, own = TRUE, year_fe = TRUE, industry_fe = TRUE, weights = NULL, contrast = NULL) {
  xn <- c(if (own) "own", paste0("p_", sources))
  sw <- if (is.null(weights)) rep(1, nrow(d)) else sqrt(weights / mean(weights))
  if (!is.null(weights)) {   # weighted within transformation through dummies
    D <- stats::model.matrix(~ factor(d$naics) + factor(d$year))
    M <- stats::lm.fit(D * sw, as.matrix(d[, c("y", xn)]) * sw)$residuals
  } else if (industry_fe) M <- cs_tfp_within(d[, c("y", xn)], d$naics, d$year)
  else M <- cs_tfp_within(d[, c("y", xn)], rep(1, nrow(d)), d$year)
  X <- M[, xn, drop = FALSE]; y <- M[, "y"]
  b <- drop(solve(crossprod(X), crossprod(X, y))); e <- y - drop(X %*% b)
  L <- diag(length(xn)); dimnames(L) <- list(xn, xn)
  if (length(contrast) && "p_autos" %in% xn) {
    l <- stats::setNames(rep(0, length(xn)), xn); l["p_autos"] <- 1
    l[paste0("p_", contrast)] <- l[paste0("p_", contrast)] - 1 / length(contrast)
    L <- rbind(L, autos_minus_mean_of_others = l)
  }
  se <- function(v) { s <- sqrt(pmax(diag(L %*% v$V %*% t(L)), 0)); q <- stats::qt(.975, v$df)
    est <- drop(L %*% b); data.frame(se = s, lo = est - q * s, hi = est + q * s, p = 2 * stats::pt(-abs(est / s), v$df), df = v$df) }
  vi <- se(cs_tfp_vcov(X, e, d$naics, d$year)); vg <- se(cs_tfp_vcov(X, e, d$io_group, d$year)); dk <- se(cs_tfp_vcov_dk(X, e, d$year))
  out <- data.frame(term = sub("^p_", "", rownames(L)), estimate = drop(L %*% b), stringsAsFactors = FALSE)
  names(vi) <- paste0(names(vi), "_ind_year"); names(vg) <- paste0(names(vg), "_group_year"); names(dk) <- paste0(names(dk), "_dk")
  out <- cbind(out, vi, vg, dk)
  # reading interval: the widest of the two two-way clusterings (fixed before estimation)
  wide <- ifelse(out$hi_group_year - out$lo_group_year >= out$hi_ind_year - out$lo_ind_year, "group_year", "ind_year")
  pick <- function(k) ifelse(wide == "group_year", out[[paste0(k, "_group_year")]], out[[paste0(k, "_ind_year")]])
  out$interval_used <- wide; for (k in c("se", "lo", "hi", "p", "df")) out[[k]] <- pick(k)
  out$mde_80pct <- cs_tfp_mde(out$se, out$df)
  rownames(out) <- NULL
  list(coef = out, X = X, y = y, e = e, b = b)
}

# --- shocks, permutation, reading ------------------------------------------------------------------------------

cs_tfp_ar1 <- function(x) { x <- x - mean(x); n <- length(x); sum(x[-1] * x[-n]) / sum(x^2) }

# How many independent shocks stand behind one source's coefficient. years = calendar years in the sample; t_eff
# discounts them for persistence of the R&D series and of the errors that load on it; groups_eff = inverse
# concentration of the squared demeaned link weights over I-O groups.
cs_tfp_shocks <- function(d, fit, s, w, rec) {
  yrs <- sort(unique(d$year)); g <- d[[paste0("g_", s)]][match(yrs, d$year)]
  ws <- w[rec$naics, s]; wd <- ws - mean(ws, na.rm = TRUE); names(wd) <- rec$naics
  et <- vapply(yrs, function(y) sum((wd[d$naics] * fit$e)[d$year == y]), 1)
  rg <- cs_tfp_ar1(g); re <- cs_tfp_ar1(et); r <- max(min(rg * re, 0.99), 0)
  a <- tapply(wd^2, rec$io_group, sum, na.rm = TRUE)
  data.frame(source = s, national_series = 1L, years = length(yrs), ar1_rd_growth = rg, ar1_error = re,
             years_effective = length(yrs) * (1 - r) / (1 + r), recipient_groups = length(a), groups_effective = 1 / sum((a / sum(a))^2),
             weight_mean = mean(ws, na.rm = TRUE), weight_p10 = unname(stats::quantile(ws, .1, na.rm = TRUE)),
             weight_p90 = unname(stats::quantile(ws, .9, na.rm = TRUE)), rd_growth_mean = mean(g), rd_growth_sd = stats::sd(g))
}

cs_tfp_permutations <- function(v) if (length(v) <= 1) matrix(v, 1) else
  do.call(rbind, lapply(seq_along(v), function(i) cbind(v[i], cs_tfp_permutations(v[-i]))))

# Autos coefficient when the national R&D series are reassigned across the source industries (all permutations).
cs_tfp_permute <- function(d, sources) {
  P <- cs_tfp_permutations(sources)
  W <- vapply(sources, function(s) d[[paste0("p_", s)]] / d[[paste0("g_", s)]], numeric(nrow(d)))
  G <- vapply(sources, function(s) d[[paste0("g_", s)]], numeric(nrow(d)))
  # demean every weight x series product once, then pick columns
  A <- list(); for (a in sources) for (b in sources) A[[paste(a, b)]] <- W[, a] * G[, b]
  M <- cs_tfp_within(cbind(y = d$y, own = d$own, do.call(cbind, A)), d$naics, d$year)
  C <- crossprod(M); k <- which(sources == CS_TFP_AUTOS)
  apply(P, 1, function(p) { j <- c("own", paste(sources, p)); solve(C[j, j], C[j, "y"])[k + 1L] })
}

# Reading rule for this supporting test, fixed before estimation. `gain`: a clear positive; `ceiling`: the largest
# coefficient treated as plausible; ruling it out is needed before saying 'no sizeable effect'.
cs_tfp_reading <- function(lo, hi, contrast_lo, ceiling) {
  if (anyNA(c(lo, hi))) return("cannot tell")
  if (hi < 0) return("counts against")
  if (lo > 0) return(if (!is.na(contrast_lo) && contrast_lo > 0) "supports: positive and above other sources" else "positive, but not above other sources")
  if (hi < ceiling) "no sizeable effect" else "cannot tell"
}
