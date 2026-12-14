# Carbon intensity of US imports by HS10 line and exporter, and the implicit carbon tariff of US tariffs
# (scripts/trade_fence_explainer/21_build_carbon_tariff.R; method in outputs/trade_fence_explainer/carbon_tariff/README.md).
# Pure functions: data frames in, data frames out, no IO.
#
# Units: intensities `e` in kg CO2e per US dollar of import value (= t per $1,000); tariff rates `tau` in percent;
# import weights `w` in dollars. Implicit carbon tariff (ICT) = duty / embodied emissions in $ per t CO2e:
# sum(tau / 100 * w) / sum(e / 1000 * w) = 10 * sum(tau * w) / sum(e * w).

# OECD ICIO 2025 activities (ISIC Rev. 4) used by the Greenhouse Gas Footprints 2025 edition.
CT_ICIO_LABELS <- c(
  A01 = "Crop and animal production", A02 = "Forestry and logging", A03 = "Fishing and aquaculture",
  B05 = "Mining of coal and lignite", B06 = "Extraction of crude petroleum and natural gas", B07 = "Mining of metal ores",
  B08 = "Other mining and quarrying", B09 = "Mining support services", C10T12 = "Food, beverages and tobacco",
  C13T15 = "Textiles, apparel and leather", C16 = "Wood and cork products", C17_18 = "Paper and printing",
  C19 = "Coke and refined petroleum", C20 = "Chemicals", C21 = "Pharmaceuticals", C22 = "Rubber and plastics",
  C23 = "Other non-metallic minerals (cement, glass, ceramics)", C241_2431 = "Iron and steel",
  C242_2432 = "Non-ferrous metals", C25 = "Fabricated metal products", C26 = "Computers, electronics and optical",
  C27 = "Electrical equipment", C28 = "Machinery n.e.c.", C29 = "Motor vehicles and parts", C301 = "Ships and boats",
  C30X301 = "Other transport equipment", C31T33 = "Other manufacturing", D = "Electricity, gas, steam",
  E = "Water, sewerage, waste and recovery", G = "Wholesale and retail trade", J58T60 = "Publishing and broadcasting")

# Census import concordance NAICS (2017; codes can end in X) -> ICIO activity. Rules are prefixes, most specific
# first. Census special codes: 910000 waste and scrap -> E (materials recovery); 920000 used merchandise -> G;
# 930000, 980000, 990000 (goods returned, special classification provisions) -> NA (left out of the estimate).
ct_naics_to_icio <- function(naics) {
  n <- toupper(gsub("[^0-9A-Za-z]", "", as.character(naics)))
  rules <- list(
    c("33151", "C241_2431"), c("33152", "C242_2432"), c("3311", "C241_2431"), c("3312", "C241_2431"),
    c("3313", "C242_2432"), c("3314", "C242_2432"), c("3254", "C21"), c("3366", "C301"), c("3364", "C30X301"),
    c("3365", "C30X301"), c("3369", "C30X301"), c("3361", "C29"), c("3362", "C29"), c("3363", "C29"),
    c("2121", "B05"), c("2122", "B07"), c("2123", "B08"), c("1153", "A02"), c("113", "A02"), c("114", "A03"),
    c("111", "A01"), c("112", "A01"), c("115", "A01"), c("211", "B06"), c("213", "B09"), c("2211", "D"),
    c("2212", "D"), c("2213", "E"), c("562", "E"), c("910000", "E"), c("920000", "G"),
    c("311", "C10T12"), c("312", "C10T12"), c("313", "C13T15"), c("314", "C13T15"), c("315", "C13T15"),
    c("316", "C13T15"), c("321", "C16"), c("322", "C17_18"), c("323", "C17_18"), c("324", "C19"), c("325", "C20"),
    c("326", "C22"), c("327", "C23"), c("332", "C25"), c("333", "C28"), c("334", "C26"), c("335", "C27"),
    c("337", "C31T33"), c("339", "C31T33"), c("511", "J58T60"), c("512", "J58T60"))
  out <- rep(NA_character_, length(n))
  for (r in rules) { k <- is.na(out) & startsWith(n, r[1]); out[k] <- r[2] }
  out
}

# HS10 -> Census NAICS. `conc`: the Census import concordance (commodity, naics). Lines missing from it (HTS
# codes created after the concordance year) take the most common NAICS of their HS8, then HS6, then HS4.
ct_hs10_naics <- function(hs10, conc) {
  conc <- unique(conc[c("commodity", "naics")])
  out <- conc$naics[match(hs10, conc$commodity)]
  level <- ifelse(is.na(out), NA_character_, "hs10")
  for (k in c(8L, 6L, 4L)) {
    miss <- is.na(out)
    if (!any(miss)) break
    key <- substr(conc$commodity, 1, k)
    tab <- stats::aggregate(list(n = rep(1L, nrow(conc))), list(key = key, naics = conc$naics), length)
    tab <- tab[order(tab$key, -tab$n, tab$naics), ]
    tab <- tab[!duplicated(tab$key), ]
    m <- tab$naics[match(substr(hs10[miss], 1, k), tab$key)]
    out[miss] <- m
    level[miss][!is.na(m)] <- paste0("hs", k)
  }
  data.frame(naics = out, naics_match = level, stringsAsFactors = FALSE)
}

# EPA / Cornerstone supply-chain factor (kg CO2e per 2024 $, without margins) for Census NAICS codes: exact 6-digit
# match, else the mean of the factors sharing the longest prefix (5, 4, 3 digits; an X-ending Census code uses its
# digits). `epa`: data frame naics (character, 6 digits), sef. `proxy`: Census code -> EPA code used instead.
ct_epa_factor <- function(naics, epa, proxy = c("910000" = "562920")) {
  n <- as.character(naics)
  n[n %in% names(proxy)] <- proxy[n[n %in% names(proxy)]]
  d <- gsub("[^0-9]", "", n)
  sef <- epa$sef[match(d, epa$naics)]
  level <- ifelse(is.na(sef), NA_character_, "naics6")
  for (k in 5:3) {
    miss <- is.na(sef) & nchar(d) >= k & !is.na(d)
    if (!any(miss)) next
    pm <- tapply(epa$sef, substr(epa$naics, 1, k), mean)
    v <- unname(pm[substr(d[miss], 1, k)])
    sef[miss] <- v
    level[miss][!is.na(v)] <- paste0("naics", k)
  }
  sef[!is.na(n) & n %in% c("930000", "980000", "990000")] <- NA_real_
  data.frame(sef = sef, sef_match = level, stringsAsFactors = FALSE)
}

# Exporter x activity intensities from the OECD Greenhouse Gas Footprints 2025 edition (emissions embodied in
# production by scope, Mt CO2e) over TiVA gross output (USD million): kg CO2e per $ of output for the chosen
# scopes (cradle to gate = S1 direct + S2 purchased energy + S3U other upstream; S3D downstream distribution left
# out). `scope`: TIME_PERIOD, EMISSIONS_ORIGIN_AREA, ACTIVITY, EMISSIONS_SCOPE, OBS_VALUE. `prod`: TIME_PERIOD,
# REF_AREA, ACTIVITY, OBS_VALUE (COUNTERPART_AREA "W").
ct_oecd_intensity <- function(scope, prod, year, scopes = c("S1", "S2", "S3U"), min_output_usd_m = 100) {
  s <- scope[scope$TIME_PERIOD == year & scope$EMISSIONS_SCOPE %in% c(scopes, "S3D"), ]
  s$OBS_VALUE <- suppressWarnings(as.numeric(s$OBS_VALUE))
  w <- stats::reshape(s[c("EMISSIONS_ORIGIN_AREA", "ACTIVITY", "EMISSIONS_SCOPE", "OBS_VALUE")],
                      idvar = c("EMISSIONS_ORIGIN_AREA", "ACTIVITY"), timevar = "EMISSIONS_SCOPE", direction = "wide")
  names(w) <- sub("^OBS_VALUE\\.", "mt_", names(w))
  names(w)[1:2] <- c("area", "activity")
  for (sc in c("S1", "S2", "S3U", "S3D")) if (!paste0("mt_", sc) %in% names(w)) w[[paste0("mt_", sc)]] <- NA_real_
  p <- prod[prod$TIME_PERIOD == year & (!"COUNTERPART_AREA" %in% names(prod) | prod$COUNTERPART_AREA %in% "W"), ]
  p$ACTIVITY[p$ACTIVITY == "C302T309"] <- "C30X301"     # TiVA codes other transport equipment C302T309, the GHG data C30X301
  w$output_usd_m <- suppressWarnings(as.numeric(p$OBS_VALUE))[match(paste(w$area, w$activity), paste(p$REF_AREA, p$ACTIVITY))]
  w$mt_gate <- rowSums(w[paste0("mt_", scopes)], na.rm = FALSE)
  ok <- !is.na(w$output_usd_m) & w$output_usd_m > 0
  per <- function(x) ifelse(ok, 1000 * x / w$output_usd_m, NA_real_)
  w$kg_per_usd <- per(w$mt_gate)
  w$kg_per_usd_s1 <- per(w$mt_S1); w$kg_per_usd_s2 <- per(w$mt_S2); w$kg_per_usd_s3u <- per(w$mt_S3U)
  w$year <- year
  # World activity average (all areas) and a thin-cell flag: cells with output below `min_output_usd_m` take the
  # world average in `kg_per_usd_used` (tiny denominators give implausible intensities, e.g. Angolan motor vehicles).
  ok2 <- ok & !is.na(w$mt_gate)
  wa <- tapply(w$mt_gate[ok2], w$activity[ok2], sum) / tapply(w$output_usd_m[ok2], w$activity[ok2], sum)
  w$kg_per_usd_world <- 1000 * unname(wa[w$activity])
  w$thin <- !ok | is.na(w$kg_per_usd) | w$output_usd_m < min_output_usd_m
  w$kg_per_usd_used <- ifelse(w$thin, w$kg_per_usd_world, w$kg_per_usd)
  us <- w[w$area == "USA", c("activity", "kg_per_usd_used")]
  w$ratio_to_usa <- w$kg_per_usd_used / us$kg_per_usd_used[match(w$activity, us$activity)]
  w[order(w$area, w$activity), c("year", "area", "activity", "mt_S1", "mt_S2", "mt_S3U", "mt_S3D", "output_usd_m",
                                  "kg_per_usd", "kg_per_usd_s1", "kg_per_usd_s2", "kg_per_usd_s3u", "kg_per_usd_world",
                                  "thin", "kg_per_usd_used", "ratio_to_usa")]
}

# HS chapter (2 digits) -> HS section label.
ct_hs_section <- function(ch) {
  n <- suppressWarnings(as.integer(ch))
  brk <- c(0, 5, 14, 15, 24, 27, 38, 40, 43, 46, 49, 63, 67, 70, 71, 83, 85, 89, 92, 93, 96, 97, 99)
  lab <- c("I Animals and animal products", "II Vegetable products", "III Fats and oils", "IV Food, beverages, tobacco",
           "V Mineral products and fuels", "VI Chemicals", "VII Plastics and rubber", "VIII Hides and leather", "IX Wood",
           "X Pulp and paper", "XI Textiles", "XII Footwear and headgear", "XIII Stone, ceramics, glass",
           "XIV Precious stones and metals", "XV Base metals", "XVI Machinery and electrical equipment",
           "XVII Vehicles and transport equipment", "XVIII Instruments", "XIX Arms", "XX Miscellaneous manufactures",
           "XXI Art", "XXII Special provisions")
  as.character(cut(n, brk, labels = lab, right = TRUE))
}

# Partner ISO3 -> OECD area: itself when the ICIO has it, else WXD (rest of the world).
ct_partner_area <- function(iso3, areas) ifelse(iso3 %in% setdiff(areas, "WXD"), iso3, "WXD")

# Within-activity product shape: the line's EPA factor over the import-weighted mean EPA factor of its activity
# (2024 US imports from all suppliers). 1 where the EPA factor is missing.
ct_product_shape <- function(sef, activity, w) {
  ok <- !is.na(sef) & !is.na(activity) & w > 0
  num <- tapply((sef * w)[ok], activity[ok], sum)
  den <- tapply(w[ok], activity[ok], sum)
  m <- as.numeric((num / den)[activity])
  shape <- sef / m
  shape[is.na(shape) | !is.finite(shape)] <- 1
  shape
}

# Parse the CBAM default-value workbook (DV correcting act, Implementing Regulation (EU) 2026/1740 correcting
# 2025/2621, Annex I): `sheets` is a named list of raw sheets read without column names (country sheets and
# "_Other Countries and Territorie"; Overview, Version History and Annex IV are skipped). Values "-", "N/A" and
# "see below" are NA; decimal commas. Returns one row per sheet x CN code.
ct_cbam_parse <- function(sheets) {
  num <- function(x) suppressWarnings(as.numeric(gsub(",", ".", trimws(as.character(x)))))
  skip <- c("Overview", "Version History", "Annex IV")
  out <- lapply(setdiff(names(sheets), skip), function(nm) {
    x <- as.data.frame(sheets[[nm]], stringsAsFactors = FALSE)
    if (ncol(x) < 5) return(NULL)
    c1 <- trimws(as.character(x[[1]]))
    code <- grepl("^[0-9]{4}( [0-9]{2})*$", c1)
    sector <- ifelse(!code & !is.na(c1) & (is.na(x[[3]]) | trimws(as.character(x[[3]])) == ""), c1, NA_character_)
    # carry the last section heading down
    idx <- cumsum(!is.na(sector)); lab <- sector[!is.na(sector)]
    sec <- ifelse(idx > 0, lab[pmax(idx, 1)], NA_character_)
    if (!any(code)) return(NULL)
    data.frame(sheet = nm, sector = sec[code], cn = c1[code], cn_digits = gsub(" ", "", c1[code]),
               description = as.character(x[[2]])[code], direct = num(x[[3]])[code], indirect = num(x[[4]])[code],
               total = num(x[[5]])[code], route = trimws(as.character(x[[6]]))[code], stringsAsFactors = FALSE)
  })
  out <- do.call(rbind, out)
  out$total[is.na(out$total) & !is.na(out$direct)] <- out$direct[is.na(out$total) & !is.na(out$direct)]
  out
}

# CBAM default (t CO2e per t of good) by ISO3 x HS6. `cbam`: ct_cbam_parse() output with an `iso3` column (sheet
# country; "OTHER" for "Other countries and territories"). A CN code of 4 or 6 digits covers every HS6 under it;
# CN codes finer than HS6 are averaged within their HS6 (CN and HTS subdivisions differ below HS6). Partners
# without a sheet (EU, EFTA: CBAM does not apply to them) get no value; ROW takes the "OTHER" sheet; a "-" in a
# country sheet falls back to that sheet's "OTHER" value. `hs6_universe`: HS6 codes to expand 4-digit headings to.
ct_cbam_hs6 <- function(cbam, hs6_universe) {
  cb <- cbam[!is.na(cbam$total), ]
  exp1 <- function(cd) if (nchar(cd) >= 6) substr(cd, 1, 6) else hs6_universe[startsWith(hs6_universe, cd)]
  rows <- lapply(seq_len(nrow(cb)), function(i) {
    h <- unique(exp1(cb$cn_digits[i]))
    if (!length(h)) return(NULL)
    data.frame(iso3 = cb$iso3[i], sector = cb$sector[i], hs6 = h, total = cb$total[i], direct = cb$direct[i],
               indirect = cb$indirect[i], stringsAsFactors = FALSE)
  })
  r <- do.call(rbind, rows)
  mn <- function(v) if (all(is.na(v))) NA_real_ else mean(v, na.rm = TRUE)
  a <- stats::aggregate(r[c("total", "direct")], r[c("iso3", "sector", "hs6")], mn)
  other <- a[a$iso3 == "OTHER", ]
  # countries with a sheet: fill codes the sheet leaves as "-" from OTHER
  ctry <- setdiff(unique(cbam$iso3), c("OTHER", NA))
  fill <- do.call(rbind, lapply(ctry, function(cc) {
    have <- a$hs6[a$iso3 == cc]
    o <- other[!other$hs6 %in% have, ]
    if (!nrow(o)) return(NULL)
    o$iso3 <- cc; o$source <- "OTHER sheet (country value missing)"; o
  }))
  a$source <- ifelse(a$iso3 == "OTHER", "OTHER sheet", "country sheet")
  out <- rbind(a, fill)
  out[order(out$iso3, out$hs6), ]
}

# Unit values ($ per tonne) by ISO3 x HS6 from Census 2024 general imports (cty_code, hs10, value, qty, unit):
# weight units only (KG, T); Census aggregate codes (< 1000, "-") dropped; Census countries outside `cty_map`
# (cty_code -> iso3) pooled as ROW. Also an all-partner HS6 value (iso3 "ALL") as the fallback.
ct_unit_values <- function(q, cty_map) {
  ci <- suppressWarnings(as.integer(q$cty_code))
  q <- q[!is.na(q$unit) & toupper(q$unit) %in% c("KG", "T") & !is.na(ci) & ci >= 1000, ]
  q$tonnes <- ifelse(toupper(q$unit) == "KG", q$qty / 1000, q$qty)
  q$iso3 <- unname(cty_map[q$cty_code]); q$iso3[is.na(q$iso3)] <- "ROW"
  q$hs6 <- substr(q$hs10, 1, 6)
  q <- q[q$tonnes > 0 & q$value > 0, ]
  a <- stats::aggregate(cbind(value, tonnes) ~ iso3 + hs6, data = q, FUN = sum)
  b <- stats::aggregate(cbind(value, tonnes) ~ hs6, data = q, FUN = sum); b$iso3 <- "ALL"
  out <- rbind(a, b[names(a)])
  out$usd_per_t <- out$value / out$tonnes
  out
}

# Totals for one group of lines: imports ($bn), embodied emissions (Mt), intensity (kg/$), and for each tariff
# column the duty ($bn, static 2024 weights), the import-weighted mean rate (%) and the ICT ($/t CO2e).
ct_totals <- function(w, e, taus) {
  ok <- !is.na(e) & !is.na(w)
  w <- w[ok]; e <- e[ok]
  em_t <- sum(e * w) / 1000
  out <- data.frame(imports_bn = sum(w) / 1e9, emissions_mt = em_t / 1e6, kg_per_usd = sum(e * w) / sum(w))
  for (nm in names(taus)) {
    t <- taus[[nm]][ok]; t[is.na(t)] <- 0
    duty <- sum(t / 100 * w)
    out[[paste0("duty_bn_", nm)]] <- duty / 1e9
    out[[paste0("rate_", nm)]] <- 100 * duty / sum(w)
    out[[paste0("ict_", nm)]] <- duty / em_t
  }
  out
}

# ct_totals() by the values of `by` (a vector the length of d's rows; NA rows dropped).
ct_by <- function(d, by, e_col, tau_cols, label = "group") {
  keep <- !is.na(by)
  sp <- split(which(keep), by[keep])
  out <- do.call(rbind, lapply(names(sp), function(g) {
    i <- sp[[g]]
    cbind(stats::setNames(data.frame(g, stringsAsFactors = FALSE), label),
          ct_totals(d$w[i], d[[e_col]][i], lapply(tau_cols, function(tc) d[[tc]][i])))
  }))
  out[order(-out$imports_bn), ]
}

# Shapiro-style carbon bias: the import-weighted slope of the tariff ($ of duty per $ of imports) on embodied
# intensity (t CO2e per $) is a $ per t CO2e gradient: negative means dirtier goods face lower tariffs (an implicit
# subsidy to embodied emissions), positive an implicit carbon tariff. `fe`: grouping vector whose weighted means are
# removed first (within-partner = across products; within-HS6 = across suppliers of the same product), or NULL.
# Also the weighted correlation of the rate with intensity and with log intensity.
ct_bias <- function(tau, e, w, fe = NULL) {
  ok <- !is.na(tau) & !is.na(e) & e > 0 & !is.na(w) & w > 0
  if (!is.null(fe)) ok <- ok & !is.na(fe)
  y <- tau[ok] / 100; x <- e[ok] / 1000; lx <- log(e[ok]); ww <- w[ok]
  dm <- function(v) {
    if (is.null(fe)) return(v - sum(ww * v) / sum(ww))
    g <- fe[ok]
    v - as.numeric((tapply(ww * v, g, sum) / tapply(ww, g, sum))[g])
  }
  yd <- dm(y); xd <- dm(x); lxd <- dm(lx)
  wcor <- function(a, b) sum(ww * a * b) / sqrt(sum(ww * a^2) * sum(ww * b^2))
  data.frame(n_lines = sum(ok), slope_usd_per_t = sum(ww * xd * yd) / sum(ww * xd^2),
             slope_pp_per_log = 100 * sum(ww * lxd * yd) / sum(ww * lxd^2),
             wcor_rate_intensity = wcor(yd, xd), wcor_rate_log_intensity = wcor(yd, lxd))
}

# Industry-level version (Shapiro's unit of observation): aggregate lines to `industry` (rate = duty / imports,
# intensity = emissions / imports), then the import-weighted slope and correlations across industries.
ct_bias_industry <- function(tau, e, w, industry) {
  ok <- !is.na(tau) & !is.na(e) & !is.na(w) & !is.na(industry)
  a <- stats::aggregate(list(tw = tau[ok] * w[ok], ew = e[ok] * w[ok], w = w[ok]), list(ind = industry[ok]), sum)
  a <- a[a$w > 0, ]
  r <- ct_bias(a$tw / a$w, a$ew / a$w, a$w)
  r$n_industries <- nrow(a); r$n_lines <- NULL
  r$spearman_unweighted <- suppressWarnings(stats::cor(a$tw / a$w, a$ew / a$w, method = "spearman"))
  r
}
