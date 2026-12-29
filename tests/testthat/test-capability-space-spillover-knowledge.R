root <- normalizePath(testthat::test_path("..", ".."), winslash = "/")
for (f in c("cs_patent_fields.R", "cs_spillover_carryover.R", "cs_spillover_knowledge.R")) source(file.path(root, "R", "capability_space", f))

skip_db <- function() { skip_if_not_installed("DBI"); skip_if_not_installed("duckdb") }
with_db <- function(code) { con <- DBI::dbConnect(duckdb::duckdb()); on.exit(DBI::dbDisconnect(con, shutdown = TRUE)); code(con) }
pat <- function(id, date, field, sub = "Z99Z", veh = field == "autos", filed = as.integer(substr(date, 1, 4)) - 2L)
  data.frame(patent_id = as.integer(id), grant_date = as.Date(date), grant_year = as.integer(substr(date, 1, 4)), filing_year = as.integer(filed),
             n_claims = 10L, primary_subclass = sub, field = field, any_vehicle = veh)
inv <- function(id, us) data.frame(patent_id = as.integer(id), inventor_id = paste0("i", id, "_", seq_along(us)), inventor_sequence = seq_along(us) - 1L, is_us = us)
org <- function(id, a, name = a) data.frame(patent_id = as.integer(id), assignee_id = a, organization = name)
cit <- function(from, to, ex = NA) data.frame(citing_id = as.integer(from), cited_id = as.integer(to), by_examiner = ex)
load <- function(con, P, I, F, C, G = data.frame(assignee_name = "none", firm_group = "none")) {
  for (x in c("P", "I", "F", "C", "G")) DBI::dbWriteTable(con, paste0("t_", x), get(x))
  run <- function(name, q) DBI::dbExecute(con, paste("CREATE TABLE", name, "AS", q))
  run("orgs", cs_sk_sql_orgs("t_F", "t_G")); run("attr", cs_sk_sql_attr("t_P", "t_I", "t_F", "orgs"))
  run
}

test_that("B1 counts leave out own-field, same-firm, foreign, late, earlier and examiner citations", {
  skip_db()
  with_db(function(con) {
    P <- rbind(pat(1, "2000-01-04", "autos"),
               pat(10, "2005-01-04", "robotics"),                 # counted
               pat(11, "2010-01-04", "other"),                    # counted: exactly ten years
               pat(12, "2010-01-05", "robotics"),                 # a day too late
               pat(13, "2005-01-04", "autos"),                    # own field
               pat(14, "2005-01-04", "robotics"),                 # same firm (second assignee)
               pat(15, "2005-01-04", "robotics"),                 # foreign inventors
               pat(16, "2005-01-04", "robotics"),                 # examiner's citation
               pat(17, "1999-01-05", "robotics"),                 # granted before the cited patent
               pat(18, "2005-01-04", "batteries", veh = TRUE),    # vehicle battery: main yes, no_vehicle_code no
               pat(19, "2005-01-04", "food"),                     # counted, unrelated field; no category in the source
               pat(20, "2005-01-04", "robotics"),                 # no organization
               pat(21, "2005-01-04", "no_primary_cpc", veh = FALSE),
               pat(22, "2005-01-04", "robotics"))                 # another id of the same company name
    I <- rbind(inv(1, c(TRUE, TRUE, FALSE)), do.call(rbind, lapply(c(10:14, 16:22), inv, us = TRUE)), inv(15, FALSE))
    F <- rbind(org(1, "a", "ACME WIDGETS INC."), org(c(10:13, 15:19, 21), "b", "BETA"), org(14, "c", "CEE"), org(14, "a", "ACME WIDGETS INC."),
               org(22, "a2", "Acme Widgets Holdings"))
    C <- rbind(cit(10:15, 1, FALSE), cit(16, 1, TRUE), cit(17:18, 1, FALSE), cit(19, 1), cit(20:22, 1, FALSE), cit(1, 900), cit(1, 901))
    run <- load(con, P, I, F, C)
    # own_code: patent 11 also carries an auto code
    DBI::dbWriteTable(con, "t_cpc", data.frame(patent_id = c(10L, 11L, 11L), cpc_group = c("B25J1/00", "Z99Z1/00", "B62D1/00")))
    run("mask", cs_sk_sql_field_mask("t_cpc"))
    run("pairs", cs_sk_sql_pairs("t_C", "attr", "mask")); run("counts", cs_sk_sql_counts("pairs", "t_C", "attr"))
    n <- DBI::dbGetQuery(con, "SELECT * FROM counts WHERE patent_id = 1")
    expect_equal(n$main, 5)                      # 10, 11, 18, 19, 22
    expect_equal(n$no_vehicle_code, 4)
    expect_equal(n$named_fields_only, 4)         # not 11
    expect_equal(n$category_known_only, 4)       # not 19
    expect_equal(n$examiner_included, 6)
    expect_equal(n$firm_groups, 4)               # not 22
    expect_equal(n$any_holder, 7)                # and 14, 20
    expect_equal(n$from_food, 1); expect_equal(n$from_pharmaceuticals, 0)
    expect_equal(n$n_back, 2); expect_identical(n$side, "US")
    expect_equal(DBI::dbGetQuery(con, "SELECT own_code FROM pairs WHERE citing_id = 11")$own_code, TRUE)
    expect_equal(DBI::dbGetQuery(con, "SELECT own_code FROM pairs WHERE citing_id = 10")$own_code, FALSE)
    # a sample patent nobody cites keeps a zero
    expect_equal(DBI::dbGetQuery(con, "SELECT count(*) AS n FROM counts WHERE patent_id = 13 AND main = 0")$n, 1)
  })
})

test_that("side of invention: majority, ties by the first known inventor, unknown stays unknown", {
  skip_db()
  with_db(function(con) {
    P <- do.call(rbind, lapply(1:5, function(i) pat(i, "2000-01-04", "autos")))
    I <- rbind(inv(1, c(TRUE, FALSE)), inv(2, c(FALSE, TRUE)), inv(3, c(NA, TRUE, FALSE)), inv(4, c(NA, NA)), inv(5, c(TRUE, TRUE)))
    load(con, P, I, org(1, "a"), cit(1, 2))
    a <- DBI::dbGetQuery(con, "SELECT side, side_strict FROM attr ORDER BY patent_id")
    expect_identical(a$side, c("US", "foreign", "US", NA, "US"))
    expect_identical(a$side_strict, c(NA, NA, NA, NA, "US"))
  })
})

test_that("exposure uses only 1998-2005 citations by US patents to US auto patents of other firms", {
  skip_db()
  with_db(function(con) {
    P <- rbind(pat(1, "1990-01-02", "autos"), pat(2, "1990-01-02", "autos"), pat(3, "1990-01-02", "computing"), pat(4, "1990-01-02", "autos"),
               pat(10, "1998-01-06", "robotics", "B25J"), pat(11, "2006-01-03", "robotics", "B25J"), pat(12, "1997-01-07", "robotics", "B25J"),
               pat(13, "2005-01-04", "robotics", "B25J"))
    I <- rbind(do.call(rbind, lapply(c(1, 3, 4, 10, 11, 12), inv, us = TRUE)), inv(2, FALSE), inv(13, FALSE))
    F <- rbind(org(1, "a"), org(2, "b"), org(3, "c"), org(4, "r"), org(10:13, "r"))
    C <- rbind(cit(10, 1:4), cit(10, 900), cit(11, 1), cit(12, 1), cit(13, 1))
    load(con, P, I, F, C)
    e <- DBI::dbGetQuery(con, cs_sk_sql_exposure("t_C", "attr"))
    expect_equal(nrow(e), 1)
    expect_equal(e$x_autos, 1)          # not the foreign auto patent (2) nor the firm's own (4)
    expect_equal(e$x_computing, 1)
    expect_equal(e$n_known, 4); expect_equal(e$n_all, 5); expect_equal(e$citing_patents, 1)
  })
})

test_that("applications respect the grant lag and the version columns", {
  skip_db()
  with_db(function(con) {
    P <- rbind(pat(1, "2010-01-05", "robotics", "B25J", filed = 2002), pat(2, "2011-01-04", "robotics", "B25J", filed = 2002),
               pat(3, "2005-01-04", "robotics", "B25J", veh = TRUE, filed = 2002))
    load(con, P, rbind(inv(1, TRUE), inv(2, TRUE), inv(3, c(TRUE, TRUE, FALSE))), org(1, "a"), cit(1, 2))
    n <- DBI::dbGetQuery(con, cs_sk_sql_applications("attr"))
    expect_equal(nrow(n), 1)
    expect_equal(c(n$n, n$n_any_lag, n$n_no_vehicle, n$n_strict), c(2, 3, 1, 1))
  })
})

test_that("first stage needs a 10% relative fall against both comparisons", {
  base <- expand.grid(field = CS_SK_ORIGINS, side = c("US", "foreign"), year = 2005:2011, stringsAsFactors = FALSE)
  base$n <- 100
  us <- base$field == "autos" & base$side == "US" & base$year >= 2009; fo <- base$field == "autos" & base$side == "foreign" & base$year >= 2009
  a <- base; a$n[us] <- 85
  r <- cs_sk_first_stage(a)
  expect_true(attr(r, "passes")); expect_equal(r$ratio[1], 0.85); expect_equal(r$us_autos_relative_to_series[2], 0.85)
  a$n[fo] <- 90                                                     # 0.85 / 0.90 = 0.944
  r <- cs_sk_first_stage(a)
  expect_false(attr(r, "passes")); expect_equal(r$us_autos_relative_to_series[r$series == "foreign autos"], 0.85 / 0.9)
})

test_that("the B1 model recovers a known ratio and the rank", {
  skip_if_not_installed("fixest"); fixest::setFixest_nthreads(1); data.table::setDTthreads(1)
  d <- expand.grid(field = CS_SK_ORIGINS, side = c("US", "foreign"), grant_year = 1995:1998, k = 1:20, stringsAsFactors = FALSE)
  rate <- c(4, 2, 2, 2, 2, 2, 8, 2)[match(d$field, CS_SK_ORIGINS)]
  d$main <- rate; d$claims_bin <- cs_sk_bin_claims(c(3, 12)[d$k %% 2 + 1]); d$back_bin <- cs_sk_bin_back(d$k); d$cluster <- d$k
  cells <- cs_sk_cells(d, "main")
  suppressWarnings({ one <- cs_sk_fit(cells); by <- cs_sk_fit(cells, TRUE)
  })   # a perfect fit has no residual variance to estimate
  expect_equal(exp(one$log_ratio), 4 / mean(c(2, 2, 2, 2, 2, 8, 2)), tolerance = 1e-5)
  expect_equal(exp(by$log_ratio[by$comparison == "chemicals_polymers"]), 0.5, tolerance = 1e-5)
  expect_equal(cs_sk_rank(by), 2L)
})

test_that("the B2 model recovers a built-in break, and only after 2008", {
  skip_if_not_installed("fixest"); fixest::setFixest_nthreads(1); data.table::setDTthreads(1)
  e <- data.frame(subclass = sprintf("S%02d", 1:30), exposure = (0:29) / 100)
  a <- merge(expand.grid(subclass = e$subclass, side = c("US", "foreign"), year = 2000:2017, stringsAsFactors = FALSE), e)
  a$n <- 1000 * exp(0.02 * (a$year - 2000) - 2 * a$exposure * (a$side == "US") * (a$year >= 2009) - 0.3 * (a$side == "US") * (a$year >= 2005))
  p <- cs_sk_panel(a, e)
  expect_equal(nrow(p), 30 * 2 * 18)
  # the exact fixture leaves no residual variance, so its errors (and the warning about them) mean nothing
  suppressWarnings({ post <- cs_sk_b2(p, "post"); ev <- cs_sk_b2(p, "event"); ols <- cs_sk_b2(p, "post", estimator = "ols"); flat <- cs_sk_b2(p, "trend") })
  expect_equal(post$estimate[post$term == "post"], -2, tolerance = 1e-4)
  expect_equal(ev$estimate[ev$term == "y2000"], 0, tolerance = 1e-4); expect_equal(ev$estimate[ev$term == "y2012"], -2, tolerance = 1e-4)
  expect_equal(ols$estimate[2], -2, tolerance = 1e-6)
  expect_equal(flat$estimate, 0, tolerance = 1e-4)
  noisy <- p; noisy$n <- round(noisy$n * (1 + 0.01 * sin(seq_len(nrow(noisy)))))
  tr <- cs_sk_b2(noisy, "post", trends = TRUE)
  expect_equal(tr$estimate[tr$term == "post"], -2, tolerance = 0.1)
  expect_true(is.na(cs_sk_b2(noisy, "trend", trends = TRUE)$estimate))                         # absorbed, not zero
  a2 <- a[!(a$subclass == "S01" & a$year == 2003 & a$side == "US"), ]
  expect_equal(cs_sk_panel(a2, e)[subclass == "S01" & year == 2003 & side == "US"]$n, 0)      # a true zero, kept
})

test_that("reading rules follow the plan", {
  expect_identical(cs_sk_read_b2(FALSE, -1, 0.1, TRUE, FALSE), "Uninformative")
  expect_identical(cs_sk_read_b2(TRUE, -1, 0.1, TRUE, FALSE), "Supports")
  expect_identical(cs_sk_read_b2(TRUE, -1, 0.1, FALSE, FALSE), "Can't tell")
  expect_identical(cs_sk_read_b2(TRUE, -1, 0.1, TRUE, TRUE), "Can't tell")
  expect_identical(cs_sk_read_b2(TRUE, 1, 0.1, TRUE, FALSE), "Counts against")
  expect_identical(cs_sk_similar_break(c(-1, -0.4, -1, 1), c(0.1, 0.1, 2, 0.1), -1), c(TRUE, FALSE, FALSE, FALSE))
  expect_identical(cs_sk_verdict("Supports", "Uninformative"), "Mixed or unsettled")
  expect_true(all(c("B60K", "B60L", "F16H") %in% cs_sk_auto_subclasses()))
})

# --- helpers of the checks chosen after the results were seen ---
test_that("all citations keep the own field and firm and drop foreign, late and examiner citations", {
  skip_db()
  with_db(function(con) {
    P <- rbind(pat(1, "2000-01-04", "autos"), pat(10, "2005-01-04", "robotics"), pat(11, "2005-01-04", "autos"), pat(12, "2010-01-05", "robotics"),
               pat(13, "2005-01-04", "robotics"), pat(14, "2005-01-04", "robotics"), pat(15, "2005-01-04", "no_primary_cpc", veh = FALSE))
    I <- rbind(do.call(rbind, lapply(c(1, 10:12, 14:15), inv, us = TRUE)), inv(13, FALSE))
    F <- rbind(org(c(1, 11), "a"), org(c(10, 12:15), "b"))
    load(con, P, I, F, rbind(cit(10:13, 1, FALSE), cit(14, 1, TRUE), cit(15, 1)))
    n <- DBI::dbGetQuery(con, cs_sk_sql_all_citations("t_C", "attr"))
    expect_equal(n$patent_id, 1); expect_equal(n$every_citation, 3)               # 10, 11 (own field and firm), 15
  })
})

test_that("the first stage can be computed without some comparison fields", {
  fs <- data.frame(series = c("US autos", "foreign autos", paste("US", setdiff(CS_SK_ORIGINS, "autos"))), mean_2005_07 = 100, mean_2009_11 = 100)
  fs$mean_2009_11[fs$series == "US autos"] <- 95; fs$mean_2009_11[fs$series == "US computing"] <- 170
  expect_equal(cs_sk_first_stage_without(fs), 0.95 / 1.1); expect_equal(cs_sk_first_stage_without(fs, "computing"), 0.95)
  expect_error(cs_sk_first_stage_without(fs[-1, ]), "missing")
})
