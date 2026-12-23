root <- normalizePath(file.path(testthat::test_path(), "..", ".."), winslash = "/", mustWork = FALSE)
for (f in c("cs_schema.R", "cs_minerals.R")) source(file.path(root, "R", "capability_space", f), local = TRUE)

# A sheet as readxl::read_excel(col_names = FALSE, col_types = "text") returns it: all text, NA for empty cells.
fx_sheet <- function(rows, ncol) {
  m <- t(vapply(rows, function(r) { r <- c(r, rep(NA_character_, ncol))[seq_len(ncol)]; as.character(r) },
                character(ncol)))
  d <- as.data.frame(m, stringsAsFactors = FALSE); names(d) <- paste0("c", seq_len(ncol)); d
}
yrs <- c("2025", "2030", "2035", "2040")
blk <- function(left, right) c(left, NA, NA, NA, NA, NA, right)
row2 <- function(l, lv, r, rv) c(l, lv, NA, r, rv)

# Layout of '2 Total supply for key minerals': title, blank, year header, blank, side-by-side blocks, notes.
iea_raw <- fx_sheet(list(
  c("Total supply for key energy transition minerals, base case (kt)"),
  c(NA),
  c(NA, yrs, NA, NA, yrs),
  c(NA),
  blk("Lithium - Mining", "Lithium - Refining"),
  c("Australia", "104", "143", "139", "120", NA, "China", "235", "369", "374", "374"),
  c("China", "69.9", "162", "150", "150", NA, "Chile", "52.1", "56.6", "58.4", "58.6"),
  c("Chile", "52.1", "56.6", "58.4", "58.6", NA, "Argentina", "15.7", "51.4", "54.1", "54.4"),
  c("Zimbabwe", "27.7", "26.6", "26.6", "26.6", NA, "United States", "1.38", "19.1", "19.7", "19.8"),
  c("Rest of world", "48.3", "151.8", "139.4", "126.8", NA, "Rest of world", "14.82", "47.5", "60.2", "60.8"),
  c("Total", "302", "540", "514", "482", NA, "Total", "319", "544", "567", "568"),
  c("Top 3 share", "0.747", "0.669", "0.675", "0.682", NA, "Top 3 share", "0.949", "0.878", "0.859", "0.858"),
  c(NA),
  blk("Cobalt - Mining", "Cobalt - Refining"),
  c("Democratic Republic of Congo", "210", "121", "106", "88.1", NA, "China", "180", "217", "243", "260"),
  c("Indonesia", "48.3", "69.1", "69.1", "66.8", NA, "Finland", "20.3", "19.9", "19.7", "19.7"),
  c("Russia", "7.69", "8.26", "8.29", "8.29", NA, "Korea", "5.83", NA, "6.51", "6.59"),
  c("China", "7.38", "7.36", "7.36", "7.36", NA, "Viet Nam", "6.17", "n/a", "17.4", "17.4"),
  c("Rest of world", "46.63", "46.28", "34.25", "29.45", NA, "Rest of world", "25.7", "34.7", "36.4", "31.3"),
  c("Total", "320", "252", "225", "200", NA, "Total clean technologies", "238", "295", "323", "335"),
  c("Top 3 share", "0.83", "0.788", "0.813", "0.814", NA, "Top 3 share", "0.868", "0.86", "0.867", "0.885"),
  c(NA),
  c("Notes: Supply projections - built from the pipeline of operating and announced projects."),
  c("\u201cBase case\u201d is assessed through their probability of coming online.")), 11)

test_that("IEA supply sheet: blocks, rows and years are read from the layout, aggregates kept as distinct codes", {
  t <- cs_min_parse_iea_supply(iea_raw)
  expect_setequal(unique(t$block_label), c("Lithium - Mining", "Lithium - Refining", "Cobalt - Mining", "Cobalt - Refining"))
  expect_equal(sort(unique(t$year)), c(2025L, 2030L, 2035L, 2040L))
  # 4 blocks x 7 rows (4-5 countries + ROW + total + top-3 share; lithium has 4 countries) x 4 years
  expect_equal(nrow(t), 4 * 7 * 4)
  x <- t[t$block_label == "Lithium - Refining" & t$year == 2025, ]
  expect_equal(x$value[x$geo_id == "USA" & x$row_type == "country"], 1.38)
  expect_equal(x$geo_id[x$row_type == "residual"], "IEA-ROW")
  expect_equal(x$geo_level[x$row_type == "residual"], "region_custom")
  expect_equal(x$geo_id[x$row_type == "total"], "WLD")
  expect_equal(x$measure_kind[x$row_type == "top3_share"], "share_published")
  expect_true(is.na(x$geo_id[x$row_type == "top3_share"]))
  # IEA names
  expect_true(all(c("COD", "KOR", "VNM") %in% t$geo_id))
  # cobalt refining total row label kept; still the table total
  ct <- t[t$block_label == "Cobalt - Refining" & t$row_type == "total", ]
  expect_true(all(ct$row_label == "Total clean technologies") && all(ct$geo_id == "WLD"))
  # blank and text cells stay distinct, never zero
  k <- t[t$block_label == "Cobalt - Refining" & t$year == 2030, ]
  expect_equal(k$status[k$geo_id %in% "KOR"], "missing")
  expect_equal(k$status[k$geo_id %in% "VNM"], "not_available")
  expect_true(all(is.na(k$value[k$geo_id %in% c("KOR", "VNM")])))
  # base year vs projections; stage tags only for battery minerals
  expect_equal(unique(t$period_role[t$year == 2025]), "base_year")
  expect_equal(unique(t$period_role[t$year > 2025]), "projection")
  expect_equal(unique(t$bsc_stage_id[t$block_label == "Lithium - Mining"]), "BSC-S1")
  expect_equal(unique(t$bsc_stage_id[t$block_label == "Cobalt - Refining"]), "BSC-S2")
  # notes rows are not data
  expect_false(any(grepl("Notes|Base case", t$row_label)))
})

test_that("IEA sheet meta reads unit, case label and notes", {
  m <- cs_min_iea_sheet_meta(iea_raw)
  expect_equal(m$unit, "kt")
  expect_equal(m$case_label, "base case")
  expect_match(m$notes, "pipeline of operating and announced projects")
  expect_match(m$notes, "probability of coming online")
  # typographic quotes are written as ASCII; double-decoded (windows-1252) quotes are repaired first
  expect_match(m$notes, "\"Base case\" is assessed", fixed = TRUE)
  expect_false(grepl("[^ -~]", m$notes))
  r <- iea_raw; r[[1]] <- gsub("\u201c", "\u00e2\u20ac\u0153", gsub("\u201d", "\u00e2\u20ac\u009d", r[[1]]))
  expect_equal(cs_min_iea_sheet_meta(r)$notes, m$notes)
})

test_that("unknown blocks and country names stop the parser instead of being dropped", {
  r <- iea_raw; r[5, 1] <- "Silicon - Mining"
  expect_error(cs_min_parse_iea_supply(r), "blocks not in")
  r <- iea_raw; r[6, 1] <- "Atlantis"
  expect_error(cs_min_parse_iea_supply(r), "unmapped country")
  expect_equal(cs_min_geo("C\u00f4te d\u2019Ivoire")$geo_id, "CIV")
  expect_equal(cs_min_geo("Korea, North")$geo_id, "PRK")
})

test_that("published arithmetic checks and shares", {
  t <- cs_min_parse_iea_supply(iea_raw)
  chk <- cs_min_iea_consistency(t)
  a <- chk[chk$block_label == "Lithium - Mining" & chk$year == 2025, ]
  expect_equal(a$sum_listed_and_rest, 302)
  expect_equal(a$top3_share_computed, (104 + 69.9 + 52.1) / 302)
  expect_lt(abs(a$top3_abs_diff), 0.005)
  # a missing cell makes the sum unavailable rather than a partial sum
  b <- chk[chk$block_label == "Cobalt - Refining" & chk$year == 2030, ]
  expect_true(is.na(b$sum_listed_and_rest))
  d <- t[t$measure_kind == "level", ]; d$series <- d$block_label
  sh <- cs_min_shares(d)
  s <- sh$summary[sh$summary$series == "Lithium - Refining" & sh$summary$year == 2025, ]
  expect_equal(s$top3, "CHN;CHL;ARG")
  expect_equal(s$us_share, 1.38 / 319)
  expect_equal(s$us_rank_among_listed, 4L)
  s2 <- sh$summary[sh$summary$series == "Lithium - Mining" & sh$summary$year == 2025, ]
  expect_true(is.na(s2$us_share))
  expect_match(s2$us_note, "not listed")
  r <- sh$country[sh$country$series == "Lithium - Mining" & sh$country$year == 2025 & sh$country$row_type == "residual", ]
  expect_true(is.na(r$rank_among_listed))
})

test_that("IEA observations: one unit per indicator, base year observed, projections modeled, valid schema", {
  t <- cs_min_parse_iea_supply(iea_raw)
  o <- cs_min_iea_observations(t, cs_min_iea_sheet_meta(iea_raw), vintage = "2026-12-21")
  expect_false(any(grepl("top3|Top 3", o$source_series_id)))
  expect_equal(nrow(o), nrow(t[t$measure_kind == "level", ]))
  expect_setequal(unique(o$indicator_id[o$period == "2025"]),
                  c("iea_cm.lithium_mining_supply", "iea_cm.lithium_refining_supply", "iea_cm.cobalt_mining_supply",
                    "iea_cm.cobalt_refining_supply"))
  expect_true(all(grepl("_base_case$", o$indicator_id[o$period != "2025"])))
  expect_equal(unique(o$evidence_type[o$period == "2025"]), "observed")
  expect_equal(unique(o$evidence_type[o$period != "2025"]), "modeled")
  expect_equal(unique(o$unit), "kt")
  expect_equal(unique(o$price_basis), "quantity")
  expect_true(all(is.na(o$capability_id)) && all(is.na(o$technology_id)) && all(is.na(o$node_id)))
  expect_equal(o$quality_flag[o$geo_id == "WLD" & o$classification_code == "Cobalt - Refining" & o$period == "2025"], "caution")
  # base-year rows: as published (observed) but caution, the column belongs to the base-case table, basis not stated
  expect_true(all(o$quality_flag[o$period == "2025" & !is.na(o$value)] == "caution"))
  expect_true(all(grepl("^IEA base-year value \\(from the base-case table\\).*does not state whether it is actual production or an estimate",
                        o$quality_note[o$period == "2025"])))
  expect_equal(nrow(cs_check_observations(o)), 0)
  schema <- yaml::read_yaml(file.path(root, "config", "capability_space", "schema.yml"))
  vocab <- yaml::read_yaml(file.path(root, "config", "capability_space", "vocab.yml"))
  expect_equal(nrow(cs_validate_table(o, "observations", schema, vocab)), 0)
  expect_false(any(duplicated(o$observation_id)))
})

# USGS MCS data release rows (text columns as published).
usgs_df <- function() {
  mk <- function(ch, sec, cty, det, unit, yr, val, notes, other) data.frame(
    `MCS chapter` = ch, Section = sec, Commodity = ch, Country = cty, Statistics = "Production", Statistics_detail = det,
    Unit = unit, Year = yr, Value = val, Notes = notes, `Is critical mineral 2025` = "Yes", `Other notes` = other,
    check.names = FALSE, stringsAsFactors = FALSE)
  li <- "(Data in metric tons, lithium content, unless otherwise specified)"
  sec <- "World Mine Production and Reserves"
  rbind(
    mk("LITHIUM", sec, "United States", "Mine production", "metric tons", "2024", "W", "", li),
    mk("LITHIUM", sec, "Australia", "Mine production", "metric tons", "2024", "82,700", "Estimated.", li),
    mk("LITHIUM", sec, "Chile", "Mine production", "metric tons", "2024", "48,900", "Reported.", li),
    mk("LITHIUM", sec, "Other countries", "Mine production", "metric tons", "2024", "\u2014", "Other countries with reported reserves include Spain.", li),
    mk("LITHIUM", sec, "World total", "Mine production: rounded", "metric tons", "2024", "222,000", "Estimated. -- Excludes U.S. production.", li),
    mk("LITHIUM", sec, "Australia", "Reserves", "metric tons", "2025", "7,000,000", "", li),
    mk("MANGANESE", "World Mine Production (manganese content) and Reserves", "Gabon", "Mine production", "thousand metric tons",
       "2024", "4,640", "", "(Data in thousand metric tons, gross weight, unless otherwise specified)"),
    mk("MANGANESE", "World Mine Production (manganese content) and Reserves", "Mali", "Mine production", "thousand metric tons",
       "2024", "NA", "", "(Data in thousand metric tons, gross weight, unless otherwise specified)"),
    mk("MANGANESE", "World Mine Production (manganese content) and Reserves", "World total", "Mine production: rounded",
       "thousand metric tons", "2024", "18,700", "", "(Data in thousand metric tons, gross weight, unless otherwise specified)"))
}
spec2 <- function() { s <- cs_min_usgs_specs(); s[s$chapter %in% c("LITHIUM", "MANGANESE"), ] }

test_that("USGS symbols map to distinct statuses and are never imputed", {
  p <- cs_min_usgs_value(c("1,234", "0", "W", "\u2014", "NA", "XX", "", "Small", "500"),
                         c("", "", "", "", "", "", "", "", "Estimated."))
  expect_equal(p$status, c("reported", "zero", "withheld_disclosure", "zero", "not_available", "not_applicable",
                           "missing", "not_available", "estimated_by_source"))
  expect_equal(p$value, c(1234, 0, NA, 0, NA, NA, NA, NA, 500))
  expect_equal(p$quality_flag, c("good", "good", "unknown", "caution", "unknown", "unknown", "unknown", "unknown", "caution"))
  expect_match(p$symbol_note[4], "em dash read as zero")
})

test_that("USGS parser keeps mine production only, checks unit and basis, maps geographies", {
  t <- cs_min_parse_usgs(usgs_df(), spec2())
  expect_equal(nrow(t), 8)            # the reserves row is not production
  expect_equal(t$status[t$geo_id == "USA"], "withheld_disclosure")
  expect_equal(t$geo_id[t$country_label == "Other countries"], "USGS-OTHER")
  expect_equal(unique(t$geo_level[t$country_label == "World total"]), "world")
  expect_equal(unique(t$unit[t$chapter == "LITHIUM"]), "metric tons (lithium content)")
  expect_equal(unique(t$unit[t$chapter == "MANGANESE"]), "thousand metric tons (manganese content)")
  bad <- usgs_df(); bad$Unit[bad$`MCS chapter` == "LITHIUM"] <- "kilograms"
  expect_error(cs_min_parse_usgs(bad, spec2()), "unexpected Unit")
  bad <- usgs_df(); bad$`Other notes`[bad$`MCS chapter` == "LITHIUM"] <- "(Data in metric tons, gross weight)"
  expect_error(cs_min_parse_usgs(bad, spec2()), "content basis")
  o <- cs_min_usgs_observations(t, vintage = "2026-12-21")
  expect_equal(nrow(cs_check_observations(o)), 0)
  schema <- yaml::read_yaml(file.path(root, "config", "capability_space", "schema.yml"))
  vocab <- yaml::read_yaml(file.path(root, "config", "capability_space", "vocab.yml"))
  expect_equal(nrow(cs_validate_table(o, "observations", schema, vocab)), 0)
  expect_match(o$quality_note[o$geo_id == "WLD" & o$indicator_id == "usgs_mcs.lithium_mine_production"], "Excludes U.S. production")
  # shares: USGS world total as denominator; the withheld US row has no share
  d <- t; d$series <- d$chapter
  s <- cs_min_shares(d)$summary
  expect_equal(s$top1_share[s$series == "LITHIUM"], 82700 / 222000)
  expect_match(s$us_note[s$series == "LITHIUM"], "withheld_disclosure")
})

test_that("every indicator the parsers emit is registered in the source fragments with one unit", {
  for (src in c("iea_critical_minerals", "usgs_mcs")) {
    y <- yaml::read_yaml(file.path(root, "config", "capability_space", "sources", paste0(src, ".yml")))
    expect_equal(y$source$source_id, src)
    ids <- vapply(y$indicators, `[[`, character(1), "indicator_id")
    expect_false(any(duplicated(ids)))
    if (src == "iea_critical_minerals") {
      bm <- cs_min_iea_block_map(); bm <- bm[bm$in_scope, ]
      want <- c(cs_min_iea_indicator_id(bm$mineral, bm$stage_slug, "base_year"),
                cs_min_iea_indicator_id(bm$mineral, bm$stage_slug, "projection"))
      expect_setequal(ids, want)
      ev <- vapply(y$indicators, `[[`, character(1), "evidence_type")
      expect_true(all(ev[grepl("_base_case$", ids)] == "modeled") && all(ev[!grepl("_base_case$", ids)] == "observed"))
    } else {
      expect_setequal(ids, cs_min_usgs_specs()$indicator_id)
      u <- vapply(y$indicators, `[[`, character(1), "unit")
      expect_equal(u[match(cs_min_usgs_specs()$indicator_id, ids)], cs_min_usgs_specs()$unit)
    }
  }
})
