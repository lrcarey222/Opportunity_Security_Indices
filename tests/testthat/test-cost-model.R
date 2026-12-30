# Cost model: the arithmetic on made-up inputs, then the shipped inputs and results.
repo_root <- normalizePath(file.path(testthat::test_path(), "..", ".."), winslash = "/", mustWork = TRUE)
p <- function(...) file.path(repo_root, ...)
source(p("R", "cost_evidence", "cost_evidence.R"), local = TRUE)
source(p("R", "cost_model", "cost_model.R"), local = TRUE)

toy_shares <- data.frame(
  product = c(rep("ore", 5), rep("cell", 3)),
  component = c("materials", "energy", "labour", "fixed_opex", "capex", "upstream:ore", "materials", "labour"),
  share = c(0.4, 0.2, 0.1, 0.1, 0.2, 0.5, 0.3, 0.2))
toy_loc <- data.frame(
  economy = rep(c("CHN", "XXX"), each = 4), product = "*",
  variable = rep(c("electricity_usd_mwh", "heat_usd_mwh", "labour_usd_hour", "wacc"), 2),
  value = c(50, 20, 5, 0.05, 100, 20, 20, 0.05),
  china_value = rep(c(50, 20, 5, 0.05), 2))
toy_params <- list(heat_share = 0, life = 10, plant_cost = 1.5, utilisation = 0.75, staffing = 0.5, yield = 0.9, materials = 1.1)
toy_ratios <- function(version) function(product, economy) cm_ratios(toy_loc, economy, function(k) toy_params[[k]], version)

test_that("the capital recovery factor repays the plant", {
  expect_equal(cm_crf(0.05, 25) * 1e9, 70.95e6, tolerance = 1e-3)   # the IEA's worked example: about 70 million
  expect_equal(cm_crf(0.15, 25) * 1e9, 154.7e6, tolerance = 1e-3)   # and about 155 million
  expect_equal(cm_crf(0, 10), 0.1)
})

test_that("China is 1 whatever the version, for a step and for a chain", {
  for (v in CM_VERSIONS) for (chain in c(TRUE, FALSE)) {
    expect_equal(cm_cost(toy_shares, "cell", "CHN", toy_ratios(v), chain)$ratio, 1)
  }
})

test_that("location only moves energy, labour and finance and nothing else", {
  x <- cm_cost(toy_shares, "ore", "XXX", toy_ratios("location_only"))
  expect_equal(x$parts[["energy"]], 20)     # share 0.2, twice the price
  expect_equal(x$parts[["labour"]], 30)     # share 0.1, four times the wage
  expect_equal(x$parts[["capex"]], 0)       # same cost of capital
  expect_equal(sum(x$parts[c("materials", "fixed_opex", "yield", "upstream")]), 0)
  expect_equal(x$ratio, 1.5)
})

test_that("the full version adds plant cost, use of capacity, staffing, materials and yield", {
  r <- toy_ratios("full")("ore", "XXX")$ratios
  expect_equal(r[["capex"]], 1.5 / 0.75)
  expect_equal(r[["fixed_opex"]], r[["capex"]])
  expect_equal(r[["labour"]], 4 * 0.5)
  x <- cm_cost(toy_shares, "ore", "XXX", toy_ratios("full"))
  not_labour <- 0.4 * 1.1 + 0.2 * 2 + 0.1 * 2 + 0.2 * 2
  expect_equal(x$ratio, not_labour / 0.9 + 0.1 * 2)   # staff per unit of good output is the same, so yield leaves labour alone
})

test_that("the causes of a chain add up to its gap, upstream steps included", {
  for (v in CM_VERSIONS) for (chain in c(TRUE, FALSE)) {
    k <- cm_causes(toy_shares, list(shares = "cell", chain = chain), "XXX", toy_ratios(v))
    expect_equal(sum(k), 100 * (cm_cost(toy_shares, "cell", "XXX", toy_ratios(v), chain)$ratio - 1))
  }
})

test_that("a price is compared with China's figure on the same basis, not with China's own row", {
  loc <- toy_loc
  loc$china_value[loc$economy == "XXX" & loc$variable == "labour_usd_hour"] <- 4   # an older year for both
  expect_equal(cm_ratios(loc, "XXX", function(k) toy_params[[k]], "location_only")$ratios[["labour"]], 5)
})

test_that("a product's own price is used before the general one", {
  loc <- rbind(toy_loc, data.frame(economy = "XXX", product = "ore", variable = "electricity_usd_mwh", value = 60, china_value = 50))
  get <- function(product) cm_ratios(loc, "XXX", function(k) toy_params[[k]], "location_only", product)$ratios[["energy"]]
  expect_equal(get("ore"), 1.2)
  expect_equal(get("cell"), 2)
})

test_that("costs a filing leaves over are the same everywhere, whatever the plant costs", {
  s <- transform(toy_shares, component = sub("fixed_opex", "other", component))
  x <- cm_cost(s, "ore", "XXX", toy_ratios("full"))
  expect_equal(x$parts[["other"]], 0)
  expect_equal(cm_cost(toy_shares, "ore", "XXX", toy_ratios("full"))$parts[["fixed_opex"]], 10)
})

test_that("bought-in parts can be held at their price in China", {
  pr <- list(shares = "cell", chain = TRUE)
  alone <- cm_gap(toy_shares, list(shares = "cell"), "XXX", toy_ratios("location_only"))
  expect_equal(cm_gap_parts_at_china_price(toy_shares, pr, "XXX", toy_ratios("location_only")), 0.5 * alone)   # half the cost is bought in
})

test_that("plant cost can be left out of a chain, and the rest keeps its proportions", {
  np <- cm_without_plant(toy_shares)
  expect_false("capex" %in% np$component)
  expect_equal(as.numeric(tapply(np$share, np$product, sum)), c(1, 1))
  # by hand: the ore costs 0.8 without its plant, so the cell costs 0.5 x 0.8 + 0.3 + 0.2 = 0.9
  expect_equal(np$share[np$product == "cell"], c(0.5 * 0.8, 0.3, 0.2) / 0.9)
  r <- toy_ratios("location_only")
  ore <- (0.4 + 0.2 * 2 + 0.1 * 4 + 0.1) / 0.8
  expect_equal(cm_gap(np, list(shares = "cell", chain = TRUE), "XXX", r), 100 * ((0.4 * ore + 0.3 + 0.2 * 4) / 0.9 - 1))
  # only the rows the config names are compared this way
  cfg <- list(products = list(cell = list(shares = "cell", chain = TRUE)), matching = list(economies = list(X = "XXX"), without_plant_cost = "b"))
  d <- data.frame(row_id = c("a", "b"), product = "cell", economy = "X")
  expect_equal(cm_estimates(d, toy_shares, cfg, r), c(cm_gap(toy_shares, cfg$products$cell, "XXX", r), cm_gap(np, cfg$products$cell, "XXX", r)))
})

test_that("the most specific parameter wins", {
  pr <- data.frame(product = c("*", "solar", "solar", "wafer"), economy = c("*", "advanced", "EU", "AUS"), parameter = "plant_cost", value = 1:4)
  eco <- list(EU = list(class = "advanced"), DEU = list(class = "advanced", like = "EU"), AUS = list(class = "advanced"), IND = list(class = "emerging"))
  get <- function(product, e) cm_param(pr, product, e, "plant_cost", c(wafer = "solar"), eco)
  expect_equal(get("wafer", "AUS"), 4)
  expect_equal(get("wafer", "DEU"), 3)          # Germany is read as the EU
  expect_equal(get("other", "DEU"), 1)          # not a solar product
  expect_equal(get("wafer", "IND"), 1)
  expect_error(cm_param(pr, "wafer", "IND", "life", c(wafer = "solar"), eco), "no value for life")
})

test_that("the parts always add up to the gap, and a chain carries its upstream step", {
  for (v in CM_VERSIONS) for (chain in c(TRUE, FALSE)) {
    x <- cm_cost(toy_shares, "cell", "XXX", toy_ratios(v), chain)
    expect_equal(sum(x$parts), 100 * (x$ratio - 1))
  }
  chain <- cm_cost(toy_shares, "cell", "XXX", toy_ratios("location_only"), TRUE)
  expect_equal(chain$parts[["upstream"]], 25)           # half the cost, 50% dearer
  expect_equal(chain$ratio, 1 + 0.25 + 0.2 * 3)
  alone <- cm_cost(toy_shares, "cell", "XXX", toy_ratios("location_only"))
  expect_equal(alone$ratio, 0.6 + 0.4 * 4)              # shares rescaled without the upstream step
})

test_that("the input checks name what is wrong", {
  expect_identical(cm_problems(toy_shares, toy_loc), character())
  expect_match(cm_problems(transform(toy_shares, share = share * 1.1), toy_loc), "do not sum to 1", all = FALSE)
  expect_match(cm_problems(toy_shares, toy_loc[toy_loc$variable != "wacc" | toy_loc$economy == "CHN", ]), "XXX wacc", all = FALSE)
  expect_match(cm_problems(toy_shares, toy_loc[toy_loc$economy != "CHN", ]), "no row for China", all = FALSE)
  expect_match(cm_problems(toy_shares, transform(toy_loc, china_value = china_value * 2)), "China's own value", all = FALSE)
  known <- list(locations = c("ore", "cell"), params = c("ore", "cell", "metals"), economies = c("CHN", "XXX", "advanced"))
  pr <- data.frame(product = c("ore", "oar"), economy = c("advanced", "YYY"), parameter = "yield", value = 1, source = "s")
  expect_match(cm_problems(toy_shares, toy_loc, pr, known = known), "unknown product: oar", all = FALSE)
  expect_match(cm_problems(toy_shares, toy_loc, pr, known = known), "unknown economy: YYY", all = FALSE)
  group_row <- transform(toy_loc[5, ], product = "metals")   # a parameter may name a group, a price may not
  expect_match(cm_problems(toy_shares, rbind(toy_loc, group_row), known = known), "unknown product: metals", all = FALSE)
})

test_that("the test's own arithmetic is right", {
  d <- data.frame(row_id = letters[1:6], product = c("p", "p", "q", "q", "r", "r"), product_group = "solar", group = "USA",
                  publisher = c("A", "B", "A", "B", "A", "B"), published = c(20, 40, 60, 70, 10, 100),
                  estimate = c(25, 35, 66, 66, 40, 60), independent = TRUE)
  expect_equal(cm_publisher_disagreement(d), 20)        # differences 20, 10 and 90
  expect_equal(cm_simple_rule(d)[1], mean(c(60, 70, 10, 100)))
  bands <- list(small_max = 15, large_min = 50)
  marks <- list(min_share_in_band_or_range = 0.667, max_abs_median_signed_error = 10)
  r <- cm_test(d, d, marks, bands, 5)
  expect_equal(r$median_abs_error, stats::median(c(5, 5, 6, 4, 30, 40)))
  expect_equal(r$share_hit, 1)                          # 40 and 60 lie inside 10 to 100
  expect_true(r$passed)
  expect_false(cm_test(d[1:4, ], d, marks, bands, 5)$passed)
  lean <- transform(d, estimate = published + 15)
  expect_false(cm_test(lean, d, marks, bands, 5)$checks$no_lean)
})

test_that("a tariff inside a published figure is taken out first", {
  expect_equal(cm_published_gap(171, 71, 14), 100 * (157 / 71 - 1))
})

# ---- the shipped inputs and results ---------------------------------------------------------------------------------
source(p("R", "cost_model", "cost_model_bundle.R"), local = TRUE)
source(p("scripts", "cost_model", "read_inputs.R"), local = TRUE)
ref <- function(...) cm_read_table(p("data", "reference", "cost_model", ...))
m <- cm_read_inputs(p)   # stops on any problem in the shipped tables

test_that("every shipped input says where it comes from, and its range holds its value", {
  for (d in list(m$locations, m$params)) {
    expect_true(all(d$tag %in% c("S", "D", "J")))
    expect_true(all(is.na(d$low) | d$low <= d$value + 1e-9))
    expect_true(all(is.na(d$high) | d$high >= d$value - 1e-9))
  }
  expect_true(all(vapply(m$cfg$sources, function(s) s$reuse %in% c("open", "cite_only"), logical(1))))
  # nothing is taken from a publisher the model is tested against, apart from those named as not independent
  tested <- unique(cm_comparisons(m$evidence, m$cfg)$publisher)
  expect_length(intersect(setdiff(tested, names(m$cfg$matching$not_independent)), c(m$shares$source, m$locations$source, m$params$source)), 0)
})

test_that("the stored comparisons are what the shipped inputs give", {
  d <- ref("test_comparisons.csv")
  for (v in CM_VERSIONS) expect_equal(d$estimate[d$version == v], cm_estimates(d[d$version == v, ], m$shares, m$cfg, m$ratios_for(v)), tolerance = 1e-4)
  a <- cm_comparisons(m$evidence, m$cfg)
  expect_equal(d$published, a$published[match(d$row_id, a$row_id)], tolerance = 1e-4)
})

test_that("the side checks and the sensitivity file belong to the shipped inputs", {
  stored <- ref("test_secondary.csv"); now <- m$secondary
  expect_identical(stored$check_id, now$check_id)
  expect_equal(stored$published, now$published, tolerance = 1e-3)
  expect_equal(stored$estimate, cm_side_checks(now, m$shares, m$cfg, m$ratios_for), tolerance = 1e-3)
  s <- ref("sensitivity.csv"); as_set <- s[s$input == "none", ]; test <- ref("test_summary.csv")
  same <- c("group", "version", "comparisons", "median_abs_error", "share_in_band_or_range", "median_signed_error", "beats_simple_rule", "passed")
  test <- test[match(paste(as_set$group, as_set$version), paste(test$group, test$version)), ]
  rownames(as_set) <- rownames(test) <- NULL
  expect_equal(as_set[same], test[same])
})

test_that("wind stays out of the test, and leaving it out decides no verdict", {
  wind <- unlist(m$cfg$matching$not_in_test)
  counted <- m$evidence$product[m$evidence$role == "estimate"]
  expect_true(all(wind %in% counted))
  d <- ref("test_comparisons.csv"); s <- ref("test_summary.csv")
  expect_false(any(d$product %in% wind))
  expect_setequal(s$group, c("solar", "batteries"))
  expect_false(any(cm_comparisons(m$evidence, m$cfg)$product %in% wind))
  with_wind <- m$cfg; with_wind$matching$not_in_test <- NULL
  all_d <- cm_comparisons(m$evidence, with_wind)
  for (i in seq_len(nrow(s))) {
    r <- cm_test(d[d$version == s$version[i] & d$product_group == s$group[i], ], all_d, m$cfg$test$marks, m$bands, m$cfg$test$min_comparisons_per_group)
    expect_identical(c(r$checks$beats_simple_rule, r$passed), c(s$beats_simple_rule[i], s$passed[i]))
  }
})

test_that("the stored results are what the comparisons give, and each verdict is all four marks", {
  all_d <- cm_comparisons(m$evidence, m$cfg); d <- ref("test_comparisons.csv"); s <- ref("test_summary.csv")
  for (i in seq_len(nrow(s))) {
    r <- cm_test(d[d$version == s$version[i] & d$product_group == s$group[i], ], all_d, m$cfg$test$marks, m$bands, m$cfg$test$min_comparisons_per_group)
    expect_equal(c(r$n, r$median_abs_error, r$share_hit, r$median_signed_error, r$simple_abs_error), c(s$comparisons[i], s$median_abs_error[i], s$share_in_band_or_range[i], s$median_signed_error[i], s$simple_rule_error[i]), tolerance = 1e-3)
    expect_identical(s$passed[i], r$passed)
  }
})

added <- unlist(m$cfg$matching$without_plant_cost)   # the two published gaps the third run added
# batteries, wages version: how often it is right and whether it passes, with some published figures set aside
battery_pass <- function(keep = ".", drop = added, publishers = unique(m$evidence$source)) {
  cfg <- m$cfg; cfg$matching$restated <- cfg$matching$restated[grepl(keep, names(cfg$matching$restated))]
  all_d <- cm_comparisons(m$evidence, cfg); all_d <- all_d[!all_d$row_id %in% drop & all_d$publisher %in% publishers, ]
  d <- all_d[all_d$product_group %in% "batteries", ]
  d$estimate <- cm_estimates(d, m$shares, cfg, m$ratios_for("location_only"))
  cm_test(d, all_d, cfg$test$marks, m$bands, 5)[c("share_hit", "passed")]
}

test_that("the battery pass rests on the restated Stanford cathode figures and on the IEA's, as the page and note say", {
  expect_equal(battery_pass(), list(share_hit = 0.7, passed = TRUE))
  expect_equal(battery_pass("^CAM"), list(share_hit = 0.7, passed = TRUE))
  expect_equal(battery_pass("^none$"), list(share_hit = 0.6, passed = FALSE))
  no_iea <- setdiff(m$evidence$source, "iea_etp_2026")
  expect_equal(battery_pass(publishers = no_iea), list(share_hit = 0.6, passed = FALSE))
  # the third run: eleven comparisons, still one to spare
  expect_equal(battery_pass(drop = NULL), list(share_hit = 8 / 11, passed = TRUE))
  expect_equal(battery_pass("^none$", drop = NULL), list(share_hit = 7 / 11, passed = FALSE))
  expect_equal(battery_pass(drop = NULL, publishers = no_iea), list(share_hit = 7 / 11, passed = FALSE))
})

test_that("the third run adds two published gaps and changes nothing else", {
  second <- ref("run_2", "test_comparisons.csv"); third <- ref("test_comparisons.csv")
  expect_setequal(setdiff(third$row_id, second$row_id), added)
  # the evidence table shows the two without counting them, and they are the only such rows the test uses
  used <- cm_comparisons(m$evidence, m$cfg)$row_id
  expect_setequal(used[m$evidence$role[match(used, m$evidence$row_id)] != "estimate"], added)
  same <- c("version", "row_id", "independent", "published", "estimate")
  bare <- function(d) { rownames(d) <- NULL; d[same] }
  expect_equal(bare(third[!third$row_id %in% added, ]), bare(second))
  s2 <- ref("run_2", "test_summary.csv"); s3 <- ref("test_summary.csv")
  expect_identical(s3[c("group", "version", "passed")], s2[c("group", "version", "passed")])
  expect_equal(s3$comparisons - s2$comparisons, rep(1L, 4))
  # the wider range turns one older comparison from wrong to right; setting the two gaps as not independent moves no verdict
  a <- cm_comparisons(m$evidence, m$cfg)
  in_range <- function(all_d) { i <- all_d[all_d$product == "module-chain" & all_d$group == "EUR", ]; third$estimate[third$row_id == "MODC-ISE-EUR" & third$version == "location_only"] >= min(i$published) }
  expect_identical(c(in_range(a[!a$row_id %in% added, ]), in_range(a)), c(FALSE, TRUE))
  a$independent[a$row_id %in% added] <- FALSE
  for (i in seq_len(nrow(s3))) {
    d <- a[a$product_group %in% s3$group[i], ]; d$estimate <- cm_estimates(d, m$shares, m$cfg, m$ratios_for(s3$version[i]))
    expect_identical(cm_test(d, a, m$cfg$test$marks, m$bands, 5)$passed, s3$passed[i])
  }
})

test_that("only a gap of cost against cost can join the test without being counted", {
  with <- function(id) { cfg <- m$cfg; cfg$matching$without_plant_cost <- c(added, id); cm_comparisons(m$evidence, cfg) }
  for (id in c("MODC-RB-EUU", "CELL-RB-CHN", "MODC-IEA26-USA", "CELL-TUM-USA45X")) expect_error(with(id), id)   # misspelt, China, a price, after credits
  expect_error(with("TUR-RB-EU"), "not in the test: TUR-RB-EU")   # wind stays out
})

test_that("what the page and note say about the two new gaps is right", {
  third <- ref("test_comparisons.csv")
  at <- function(id, v, col) round(third[[col]][third$row_id == id & third$version == v])
  expect_equal(c(at("CELL-RB-EU", "full", "published"), at("MODC-RB-EU", "full", "published")), c(45, 34))
  expect_equal(c(at("CELL-RB-EU", "location_only", "estimate"), at("CELL-RB-EU", "full", "estimate"), at("MODC-RB-EU", "location_only", "estimate"), at("MODC-RB-EU", "full", "estimate")), c(37, 51, 44, 68))
  # right for the wrong reason: the causes, in points of the cost in China without plant, on the slide's own cost lines
  np <- cm_without_plant(m$shares)
  own <- function(step, v) cm_cost(np, step, "EU", m$ratios_for(v), TRUE)$parts
  weight <- function(step, of) np$share[np$product == of & np$component == paste0("upstream:", step)]
  slide <- function(china, eu) 100 * (eu - china) / sum(china)   # materials, energy, labour, overhead
  expect_equal(round(slide(c(60, 2, 7, 7), c(88, 3, 11, 11))), c(37, 1, 5, 5))
  expect_equal(round(slide(c(129, 19, 9, 43), c(149, 56, 18, 43))[2]), 18); expect_equal(slide(c(129, 19, 9, 43), c(149, 56, 18, 43))[3], 4.5)
  for (v in CM_VERSIONS) {   # cathode and anode are bought materials on the slide
    cell <- own("battery-cells", v)
    expect_equal(round(cell[["labour"]]), 29)
    expect_equal(round(cell[["materials"]] + cell[["upstream"]]), c(location_only = 6, full = 10)[[v]])
  }
  # on solar the slide counts the energy in silicon as a material
  w <- 1; without_silicon <- c(energy = 0, labour = 0)
  for (k in list(c("module-assembly", "pv-cell"), c("pv-cell", "wafer"), c("wafer", NA))) {
    without_silicon <- without_silicon + w * own(k[1], "location_only")[c("energy", "labour")]
    if (!is.na(k[2])) w <- w * weight(k[2], k[1])
  }
  expect_equal(round(unname(without_silicon)), c(13, 24))
  # with plant cost left in
  s <- ref("test_secondary.csv"); s <- s[grepl("^GAP-RB", s$check_id), ]
  expect_equal(round(s$estimate[match(paste0("GAP-RB-", c("CELL-EU-LOC", "CELL-EU-FULL", "MODC-EU-LOC", "MODC-EU-FULL")), s$check_id)]), c(32, 55, 39, 75))
})

test_that("every run stays on file, the marks are as registered, and no estimate is exported", {
  marks <- m$cfg$test$marks
  expect_identical(marks, list(max_median_abs_error = "publisher_disagreement", min_share_in_band_or_range = 0.667, max_abs_median_signed_error = 10L, must_beat = "economy_average_leave_product_out"))
  first <- ref("run_1", "test_summary.csv")
  expect_false(any(first$passed))
  expect_equal(first$share_in_band_or_range, c(0.6, 0.568, 0.2, 0.864))
  second <- ref("run_2", "test_summary.csv")
  expect_equal(second$passed, c(TRUE, FALSE, FALSE, FALSE))
  expect_equal(second$share_in_band_or_range, c(0.7, 0.545, 0.3, 0.864))
  expect_identical(vapply(m$cfg$test$runs, `[[`, character(1), "results"), c("run_1", "run_2", "."))
  expect_false(m$cfg$test$shows_estimates)
  b <- cm_bundle(m$shares, lapply(m$cfg$test$runs, function(r) list(summary = ref(r$results, "test_summary.csv"), comparisons = ref(r$results, "test_comparisons.csv"))), m$cfg)
  expect_setequal(names(b), c("schema", "version", "as_of", "groups", "makeup", "runs", "sources"))
  shipped <- jsonlite::fromJSON(p("dashboard", "public", "data", "cost-evidence", "cost-model.json"), simplifyVector = FALSE)
  expect_equal(jsonlite::fromJSON(jsonlite::toJSON(b, auto_unbox = TRUE, na = "null", null = "null", digits = NA), simplifyVector = FALSE), shipped)
  on <- m$cfg; on$test$shows_estimates <- TRUE
  expect_error(cm_bundle(m$shares, list(), on), "carries no estimates")
})
