root <- normalizePath(testthat::test_path("..", ".."), winslash = "/")
for (f in c("cs_patent_fields.R", "cs_spillover_carryover.R")) source(file.path(root, "R", "capability_space", f))

skip_db <- function() { skip_if_not_installed("DBI"); skip_if_not_installed("duckdb") }
with_db <- function(code) { con <- DBI::dbConnect(duckdb::duckdb()); on.exit(DBI::dbDisconnect(con, shutdown = TRUE)); code(con) }

pat <- function(id, y, field, veh = FALSE) data.frame(patent_id = as.integer(id), grant_year = as.integer(y), field = field, any_vehicle = veh)
inv <- function(id, who, us = TRUE) data.frame(patent_id = as.integer(id), inventor_id = who, is_us = us)
org <- function(id, firm, name = firm, weight = 1) data.frame(patent_id = as.integer(id), assignee_id = firm, organization = name, weight = weight)

test_that("inventor sample: earlier target, inactivity, vehicle target patents and foreign origin are handled", {
  skip_db()
  with_db(function(con) {
    P <- rbind(pat(1, 2003, "autos", TRUE), pat(2, 2008, "batteries"),                                     # ann: auto -> battery, a mover
               pat(3, 1999, "batteries"), pat(4, 2003, "autos", TRUE), pat(5, 2008, "batteries"),            # bob: earlier target
               pat(6, 2003, "autos", TRUE),                                                                 # cat: inactive afterwards
               pat(7, 2003, "autos", TRUE), pat(8, 2008, "batteries", TRUE),                                 # dee: vehicle battery only
               pat(9, 2003, "autos", TRUE), pat(10, 2008, "batteries"),                                      # eve: origin patent abroad
               pat(11, 2002, "computing"), pat(12, 2004, "autos", TRUE), pat(13, 2010, "other"),             # fay: tie, stays
               pat(14, 2003, "autos", TRUE), pat(15, 2005, "batteries"), pat(16, 2008, "batteries"))          # gus: target inside the window
    I <- rbind(inv(1:2, "ann"), inv(3:5, "bob"), inv(6, "cat"), inv(7:8, "dee"), inv(9, "eve", FALSE), inv(10, "eve"), inv(11:13, "fay"), inv(14:16, "gus"),
               inv(2, "ann"))                                                                               # a repeated pair counts once
    F <- rbind(org(1, "f1", "FORD MOTOR"), org(2, "f2", "FORD GLOBAL"), org(4:5, "f1", "FORD MOTOR"), org(8, "f1", "FORD MOTOR"), org(7, "f1", "FORD MOTOR"), org(16, "g", "GUSCO"))
    for (x in c("P", "I", "F")) DBI::dbWriteTable(con, paste0("t_", x), get(x))
    run <- function(name, q) DBI::dbExecute(con, paste("CREATE TABLE", name, "AS", q))
    run("ids", cs_sc_sql_inventor_ids("t_I", "t_P")); run("ip", cs_sc_sql_ip("t_I", "t_P", "ids"))
    iv <- DBI::dbGetQuery(con, paste("SELECT s.inventor_id, v.* FROM (", cs_sc_sql_inventor_windows("ip"), ") v JOIN ids s USING (iid) ORDER BY 1"))
    expect_identical(iv$inventor_id, c("ann", "bob", "cat", "dee", "fay", "gus"))                            # eve has no US origin patent
    expect_true(all(iv$w == 1))
    main <- cs_sc_outcome(iv, "batteries"); all <- cs_sc_outcome(iv, "batteries", "all_patents")
    expect_identical(main$status, c("at_risk", "prior_target", "inactive_next", "at_risk", "at_risk", "prior_target"))
    expect_identical(main$y, c(1L, NA, NA, 0L, 0L, NA))                                                      # dee's vehicle battery is dropped
    expect_identical(all$y, c(1L, NA, NA, 1L, 0L, NA))                                                       # and counted beside it
    as <- cs_sc_assign(iv)                                                                                   # fay: half in each origin
    expect_equal(c(sum(as$weight[as$origin == "autos"]), sum(as$weight[as$origin == "computing"])), c(5.5, 0.5))
    expect_equal(sum(cs_sc_assign(iv, "any_membership")$weight), 7)

    mv <- DBI::dbGetQuery(con, paste("SELECT s.inventor_id, m.* FROM (", cs_sc_sql_moves("ip", "t_F"), ") m JOIN ids s USING (iid) ORDER BY 1"))
    a <- mv[mv$inventor_id == "ann" & mv$version == "outside_autos", ]
    expect_false(a$same_id); expect_true(a$same_word)                                                        # two ids of one name
    expect_true(mv$same_id[mv$inventor_id == "dee"]); expect_identical(mv$version[mv$inventor_id == "dee"], "all_patents")
    g <- mv[mv$inventor_id == "gus" & mv$version == "outside_autos", ]
    expect_true(g$target_has_org); expect_false(g$origin_has_org)
  })
})

test_that("firm sample: ten patents, US majority, and entry needs two target patents", {
  skip_db()
  with_db(function(con) {
    P <- rbind(pat(1:10, 2003, "autos", TRUE), pat(11:20, 2003, "autos", TRUE), pat(21:30, 2003, "computing"), pat(31:39, 2003, "autos", TRUE),
               pat(41:50, 2004, "computing"), pat(101:102, 2007, "robotics"), pat(103, 2007, "robotics"), pat(104, 2007, "robotics", TRUE), pat(105:106, 2008, "robotics"),
               pat(107, 1990, "robotics"), pat(108:109, 2008, "robotics"))
    F <- rbind(org(c(1:10, 101:102), "two"), org(c(11:20, 103:104), "one"), org(c(21:30, 105:106), "half"), org(31:39, "small"), org(c(41:50, 107:109), "early"))
    I <- rbind(inv(1:10, "a"), inv(11:20, "b"), inv(21:25, "c"), inv(26:30, "c", FALSE), inv(31:39, "d"), inv(41:50, "e"))
    for (x in c("P", "I", "F")) DBI::dbWriteTable(con, paste0("t_", x), get(x))
    DBI::dbExecute(con, paste("CREATE TABLE fp AS", cs_sc_sql_firm_patents("t_P", "t_F")))
    f <- DBI::dbGetQuery(con, paste(cs_sc_sql_firm_windows("fp", "t_I"), "ORDER BY 1"))
    expect_identical(f$assignee_id, c("early", "half", "one", "two"))                                        # nine patents is not enough
    expect_identical(cs_sc_us_firm(f$n_us, f$n_located), c(TRUE, FALSE, TRUE, TRUE))                         # exactly half is not a majority
    o <- function(v) cs_sc_outcome(f, "robotics", v, min_next = 2L, need_active = FALSE)
    expect_identical(o("outside_autos")$status, c("prior_target", rep("at_risk", 3)))
    expect_identical(o("outside_autos")$y, c(NA, 1L, 0L, 1L))                                                # one plain + one vehicle patent = one
    expect_identical(o("all_patents")$y, c(NA, 1L, 1L, 1L))
    expect_equal(f$f_autos, c(0, 0, 10, 10)); expect_equal(f$n_fields, rep(1, 4))
  })
  expect_true(is.na(cs_sc_us_firm(0, 0)))
})

test_that("bins put each value in the stated range", {
  expect_identical(as.character(cs_sc_bin_patents(c(1, 2, 4, 9, 19, 20))), c("1", "2", "3-4", "5-9", "10-19", "20+"))
  expect_identical(as.character(cs_sc_bin_years(c(0, 4, 5, 30))), c("0-4", "0-4", "5-9", "30+"))
  expect_identical(as.character(cs_sc_bin_firm(c(NA, 1, 9, 10, 1e4))), c("no organization", "1-9", "1-9", "10-99", "10000+"))
})

test_that("the rate ratio equals the hand-computed one, and controls remove a composition gap", {
  skip_if_not_installed("fixest")
  cell <- function(origin, b, y, n, cl) data.frame(origin = origin, w = 1L, b_patents = b, b_years = "x", b_firm = "x", y = y, n = n, cluster = cl)
  # Within each bin autos move at twice the comparison rate; autos sit mostly in the low-rate bin.
  d <- rbind(cell("autos", "lo", c(16, 20), c(450, 450), 1:2), cell("autos", "hi", c(18, 22), c(50, 50), 3:4),
             cell("computing", "lo", c(1, 1), c(50, 50), 5:6), cell("computing", "hi", c(80, 100), c(450, 450), 7:8))
  raw <- cs_sc_ratio_pooled(d, "autos", "none")
  expect_equal(exp(raw$log_ratio), (76 / 1000) / (182 / 1000), tolerance = 1e-6)
  adj <- cs_sc_ratio_pooled(d, "autos")
  expect_equal(exp(adj$log_ratio), 2, tolerance = 1e-6)                                                        # 4% / 2% and 40% / 20%
  expect_gt(adj$se, 0)
  d2 <- d; d2$y[d2$origin == "autos"] <- 0
  expect_true(is.na(cs_sc_ratio_pooled(d2, "autos")$log_ratio)); expect_match(cs_sc_ratio_pooled(d2, "autos")$note, "not estimable")
  each <- cs_sc_ratio_each(d)
  expect_equal(each$log_ratio[each$contrast == "autos / computing"], adj$log_ratio, tolerance = 1e-6)
  expect_true(is.na(each$log_ratio[each$contrast == "autos / aerospace"]))                                    # no aerospace movers here
  expect_true(is.na(each$log_ratio[grepl("equal-weight", each$contrast)]))
})

test_that("the firm model recovers group rates when firms are fully specialised", {
  # 100 firms wholly in each origin; the covariates do not vary with the outcome. Entry: autos 40%, the others 10%.
  k <- length(CS_SC_ORIGINS)
  d <- data.frame(o = rep(CS_SC_ORIGINS, each = 200)); for (o in CS_SC_ORIGINS) d[[paste0("s_", o)]] <- as.numeric(d$o == o)
  d$y <- as.integer(rep(1:100, 2 * k) <= ifelse(d$o == "autos", 40, 10))
  set.seed(1); d <- rbind(d, transform(d, o = "rest")); d[d$o == "rest", paste0("s_", CS_SC_ORIGINS)] <- 0
  d$log_patents <- stats::rnorm(nrow(d)); d$n_fields <- sample(1:5, nrow(d), TRUE); d$us_share <- stats::runif(nrow(d), 0.5, 1)
  d$w <- 1L; d$cluster <- seq_len(nrow(d))
  for (link in c("logit", "linear")) {
    m <- cs_sc_firm_model(d, "autos", link); a <- m[m$contrast == "autos / mean of other seven", ]
    expect_equal(a$p_tested, 0.40, tolerance = 0.05); expect_equal(a$p_comparison, 0.10, tolerance = 0.05)
    expect_equal(a$change, a$p_tested - a$p_comparison); expect_equal(a$mean_rate, mean(d$y))
    # Close to the two-sample standard error: sqrt(.4*.6/200 + .1*.9/1400)
    expect_equal(a$se_change, sqrt(0.24 / 200 + 0.09 / 1400), tolerance = 0.1)
  }
  d$y <- 0L
  expect_true(all(is.na(cs_sc_firm_model(d)$change)))
})

test_that("reading rules follow the plan's table", {
  w <- c(1.5, 1.3, 1.4, 0.9)
  expect_identical(cs_sc_read(1.4, 1.1, 1.8, w, 2, TRUE), "Supports")
  expect_identical(cs_sc_read(1.4, 1.1, 1.8, w, 4, TRUE), "Can't tell")               # rank
  expect_identical(cs_sc_read(1.4, 1.1, 1.8, c(1.5, 1.3, NA, 0.9), 2, TRUE), "Can't tell")  # two windows
  expect_identical(cs_sc_read(1.4, 1.1, 1.8, w, 2, FALSE), "Can't tell")              # unrelated fields
  expect_identical(cs_sc_read(1.15, 1.05, 1.2, w, 1, TRUE), "Can't tell")             # above 1 but small
  expect_identical(cs_sc_read(0.8, 0.7, 0.95, w, 8, FALSE), "Counts against")
  expect_identical(cs_sc_read(1.02, 0.9, 1.2, w, 5, FALSE), "No difference from other industries")
  expect_identical(cs_sc_read(1.02, 0.7, 1.5, w, 5, FALSE), "Can't tell")
  expect_identical(cs_sc_read(NA, NA, NA, w, 5, FALSE), "Can't tell")
  expect_identical(cs_sc_verdict("Supports", "Can't tell"), "Mixed or unsettled")
  expect_identical(cs_sc_verdict("Counts against", "Counts against"), "Contradicted")
  h <- cs_sc_holm(c(3, 1, 2.5, 0), rep(1, 4))
  expect_equal(h$p_holm, stats::p.adjust(2 * stats::pnorm(-c(3, 1, 2.5, 0)), "holm"))
  expect_equal(h$holm_level, 1 - 0.05 / c(4, 2, 3, 1))
  expect_true(cs_sc_clearly_smaller(1, 0.1, 0, 0.1)); expect_false(cs_sc_clearly_smaller(0.2, 0.1, 0, 0.1))
})

# --- helpers of the checks chosen after the results were seen ---
test_that("holders are sorted into carmakers, large suppliers and everyone else", {
  g <- utils::read.csv(file.path(root, "data", "capability_space", "concordances", "patents_firm_groups.csv"), stringsAsFactors = FALSE)
  k <- function(x) cs_sc_auto_holder(x, g)
  expect_identical(k(c("GM GLOBAL TECHNOLOGY OPERATIONS LLC", "FORD GLOBAL TECHNOLOGIES, LLC", "KABUSHIKI KAISHA TOYOTA JIDOSHOKKI", "Tesla, Inc.", "Dr. Ing. h.c. F. Porsche Aktiengesellschaft", "VOLVO CAR CORPORATION", "Atieva, Inc.")),
                   rep("carmaker", 7))
  expect_identical(k(c("Robert Bosch GmbH", "Bosch Battery Systems LLC", "DENSO CORPORATION", "Delphi Technologies")), rep("large supplier", 4))
  # battery makers, and names that only contain or resemble a carmaker's
  expect_identical(k(c("LG Chem, Ltd.", "PANASONIC CORPORATION", "SAUDI ARABIAN OIL COMPANY", "THE CHILDREN'S HOSPITAL OF PHILADELPHIA", "NISSAN CHEMICAL CORPORATION", "Delphian Corporation", "Lucida Research LLC", NA)), rep("", 8))
  expect_error(cs_sc_auto_holder("x", g[g$firm_group != "Ford", ]), "Ford")
})

test_that("a target patent counts as held by a carmaker when any of its organizations is one", {
  skip_db()
  with_db(function(con) {
    ip <- data.frame(iid = c(1L, 1L, 2L, 3L, 4L, 5L, 5L, 6L), patent_id = c(1:4, 5L, 6:7, 8L), w = 2L, field = c(rep("batteries", 7), "autos"),
                     any_vehicle = c(rep(FALSE, 6), TRUE, FALSE), is_us = TRUE, grant_year = 2008L)
    F <- rbind(org(1, "f", "Ford Motor"), org(2, "x", "Other"), org(3, "f", "Ford Motor"), org(3, "x", "Other"), org(4, "b", "Bosch"), org(6, "f", "Ford Motor"), org(7, "x", "Other"))
    DBI::dbWriteTable(con, "ip", ip); DBI::dbWriteTable(con, "fi", F)
    DBI::dbWriteTable(con, "k", data.frame(organization = c("Ford Motor", "Bosch"), kind = c("carmaker", "large supplier")))
    h <- DBI::dbGetQuery(con, paste(cs_sc_sql_target_holders("ip", "fi", "k"), "ORDER BY iid"))
    expect_identical(h$iid, 1:5); expect_true(all(h$w == 1))                      # the auto patent of 6 is no target patent
    expect_identical(h$not_carmaker, c(TRUE, FALSE, TRUE, TRUE, FALSE))           # 2 is jointly held; 4 names nobody; 5's other patent has a vehicle code
    expect_identical(h$not_auto_firm, c(TRUE, FALSE, FALSE, TRUE, FALSE))
  })
})

test_that("the ratio against chosen origins uses only those, and the rank chance follows the rates", {
  skip_if_not_installed("fixest")
  rate <- c(autos = 0.10, aerospace = 0.10, metalworking_machinery = 0.10, electrical_equipment = 0.10, semiconductors = 0.10, computing = 0.02, chemicals_polymers = 0.02, medical_devices = 0.02)
  d <- do.call(rbind, lapply(names(rate), function(o) data.frame(origin = o, w = 1L, b_patents = "x", b_years = "x", b_firm = "x", y = 1000 * rate[[o]] * c(0.9, 1.1), n = 1000, cluster = paste(o, 1:2))))
  a <- cs_sc_ratio_against(d, CS_SC_HARDWARE)
  expect_equal(exp(a$log_ratio), 1, tolerance = 1e-6)
  expect_identical(a$contrast, "autos / aerospace + metalworking_machinery + electrical_equipment + semiconductors")
  expect_equal(exp(cs_sc_ratio_against(d, c("computing", "medical_devices"))$log_ratio), 5, tolerance = 1e-6)
  expect_equal(cs_sc_ratio_against(d, setdiff(CS_SC_ORIGINS, "autos"))$log_ratio, cs_sc_ratio_pooled(d, "autos")$log_ratio)
  expect_error(cs_sc_ratio_against(d, "autos"), "Not a comparison"); expect_error(cs_sc_ratio_against(d, "space"), "Not a comparison")
  set.seed(1); z <- matrix(stats::rnorm(4000 * 7), ncol = 7)
  up <- d; up$y[up$origin == "autos"] <- 300; low <- d; low$y[low$origin == "autos"] <- 2
  expect_equal(cs_sc_rank_chance(up, z), 1); expect_equal(cs_sc_rank_chance(low, z), 0)
  p <- cs_sc_rank_chance(d, z); expect_gt(p, 0.4); expect_lt(p, 0.8)             # five equal origins: about three in five
})
