# Industrial Capability Space: occupational diagnostics helpers (pure).
cs_root <- normalizePath(testthat::test_path("..", ".."), winslash = "/", mustWork = TRUE)
for (f in c("cs_analysis.R", "cs_diag_occupations.R")) source(file.path(cs_root, "R", "capability_space", f), local = TRUE)

test_that("SOC patterns expand wildcards and group codes but keep detailed codes exact", {
  rx <- cs_diag_occupations_soc_regex(c("17-2141", "17-2110", "51-20XX", "51-0000", "bad"))
  expect_true(grepl(rx[1], "17-2141")); expect_false(grepl(rx[1], "17-2142"))
  expect_true(all(grepl(rx[2], c("17-2111", "17-2112")))); expect_false(grepl(rx[2], "17-2121"))
  expect_true(grepl(rx[3], "51-2092")); expect_false(grepl(rx[3], "51-3011"))
  expect_true(grepl(rx[4], "51-9124"))
  expect_true(is.na(rx[5]))
})

test_that("OCCP -> SOC matching counts matches and major groups split equally", {
  map <- data.frame(from_code = c("1460", "7750", "9999"), to_code = c("17-2141", "51-20XX", "11-1011"))
  m <- cs_diag_occupations_match_soc(map, c("17-2141", "51-2092", "51-2099", "53-7062"))
  expect_equal(sort(m$soc[m$from_code == "7750"]), c("51-2092", "51-2099"))
  expect_equal(unique(m$n_match[m$from_code == "7750"]), 2L)
  expect_false("9999" %in% m$from_code)
  a <- cs_diag_occupations_major_alloc(data.frame(from_code = c("x", "x", "y"), to_code = c("17-3027", "51-9061", "51-1011")))
  expect_equal(a$weight[a$from_code == "x"], c(0.5, 0.5))
  expect_equal(a$allocation[a$from_code == "y"], "single")
})

test_that("flags follow the documented definitions", {
  f <- cs_diag_occupations_flags(c("17-2141", "17-1011", "19-3011", "19-2031", "11-9041", "51-4121", "49-9041"))
  expect_equal(f$engineering, c(TRUE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE))
  expect_equal(f$stem, c(TRUE, TRUE, FALSE, TRUE, TRUE, FALSE, FALSE))
  expect_true(f$production[6]); expect_true(f$maintenance[7])
})

test_that("OEWS broad roll-up prefers a reported broad value and never double counts", {
  e <- data.frame(industry = "A", soc = c("51-2090", "51-2092", "51-2099", "17-2141", "17-2112", "51-0000"),
                  value = c(100, 60, 40, 10, NA, 300))
  b <- cs_diag_occupations_oews_broad(e)
  expect_equal(b$value[b$broad == "51-2090"], 100)
  expect_equal(b$basis[b$broad == "51-2090"], "broad_reported")
  expect_equal(b$value[b$broad == "17-2140"], 10)
  expect_true(is.na(b$value[b$broad == "17-2110"]))   # requested but not published stays missing
  expect_false(any(b$broad == "51-0000"))
})

test_that("OEWS vectors use a common basis plus major-group residuals", {
  e <- data.frame(industry = rep(c("A", "B"), each = 5),
                  soc = rep(c("00-0000", "51-0000", "17-0000", "51-4121", "17-2141"), 2),
                  value = c(100, 60, 20, 10, 5, 200, 100, 40, NA, 20))
  req <- rbind(e[, c("industry", "soc")], data.frame(industry = "A", soc = "51-9061"))
  v <- cs_diag_occupations_oews_vectors(e, req)
  expect_setequal(unique(v$dim), c("51-4120", "17-2140", "51-other", "17-other"))   # 51-9061 not requested for B
  expect_equal(v$share[v$industry == "A" & v$dim == "51-other"], 0.5)
  expect_equal(v$employment[v$industry == "B" & v$dim == "51-4120"], 0)            # unpublished -> 0 in the vector
  expect_equal(unique(v$n_unpublished[v$industry == "B"]), 1)
})

test_that("splitting employment to SOC reports coverage", {
  emp <- data.frame(industry = "A", occ = c("7750", "0000"), employment = c(100, 50))
  m <- data.frame(from_code = c("7750", "7750"), soc = c("51-2092", "51-2099"), n_match = 2L)
  r <- cs_diag_occupations_split_to_soc(emp, m)
  expect_equal(sum(r$emp$employment), 100)
  expect_equal(r$coverage$coverage, 100 / 150)
})

test_that("profile similarity centres elements across industries", {
  p <- rbind(a = c(3, 2, 1), b = c(3.1, 2.1, 0.9), c = c(2, 3, 2))
  colnames(p) <- c("e1", "e2", "e3")
  s <- cs_diag_occupations_profile_similarity(p)
  expect_equal(unname(diag(s)), c(1, 1, 1))
  expect_true(s["a", "b"] > s["a", "c"])
  expect_equal(attr(s, "n_basis"), 3L)
})

test_that("element names resolve by domain prefix, leaves included at any depth", {
  cm <- data.frame(element_id = c("2.C.4.a", "2.A.1.e", "2.C.10", "2.C"), element_name = c("Mathematics", "Mathematics", "Transportation", "Knowledge"))
  expect_equal(cs_diag_occupations_resolve(c("Mathematics", "Transportation", "Nope"), cm, "2.C.")$element_id, c("2.C.4.a", "2.C.10", NA))
  expect_equal(cs_diag_occupations_resolve("Mathematics", cm, c("2.A.", "2.B."))$element_id, "2.A.1.e")
})

test_that("validation is per capability and transferability stays at occupation level", {
  scored <- data.frame(capability_id = "C1", soc = c("17-2141", "17-2112"), score = c(2, 1), rank = 1:2)
  curated <- data.frame(capability_id = "C1", soc = c("17-2141", "51-9061", "99-9999"))
  alls <- data.frame(capability_id = "C1", soc = c("17-2141", "17-2112", "51-9061"), score = c(2, 1, -1), pct_rank = c(1, 0.95, 0.3))
  v <- cs_diag_occupations_validation(scored, curated, alls)
  expect_equal(v$n_overlap, 1L)
  expect_equal(v$curated_low, "51-9061(p30)")
  expect_equal(v$curated_unscored, "99-9999")
  tr <- cs_diag_occupations_transferability(data.frame(capability_id = "C1", soc = c("a", "b", "c")),
                                            data.frame(soc = c("a", "b", "c"), employment = c(100, 100, NA)),
                                            data.frame(soc = c("a", "b"), employment = c(10, NA)), tag = "auto")
  expect_equal(nrow(tr), 3L)                       # occupation level: nothing summed to the capability
  expect_equal(tr$auto_share, c(0.1, NA, NA))      # b: auto unpublished; c: cross-industry unpublished
  expect_equal(names(tr), c("capability_id", "soc", "employment_xind", "employment_auto", "auto_share"))
  expect_false(any(c("share_outside_auto", "employment_total") %in% names(tr)))
  trf <- cs_diag_occupations_transferability(data.frame(capability_id = "C1", soc = "a"), data.frame(soc = "a", employment = 50),
                                             data.frame(soc = "a", employment = 5))
  expect_equal(names(trf)[4:5], c("employment_focal", "focal_share"))   # neutral default
  expect_equal(trf$focal_share, 0.1)
})

test_that("focal column names take the technology tag only on whole tokens", {
  x <- c("emp_focal", "share_focal", "sample_n_focal", "focal_share", "employment_focal", "focality", "n_focals", "lq")
  expect_equal(cs_diag_occupations_tag_names(x, "auto"),
               c("emp_auto", "share_auto", "sample_n_auto", "auto_share", "employment_auto", "focality", "n_focals", "lq"))
  expect_identical(cs_diag_occupations_tag_names(x, "focal"), x)
  expect_error(cs_diag_occupations_tag_names(x, "bad tag"))
})

test_that("--technology is parsed with an auto default and validated", {
  expect_equal(cs_diag_occupations_parse_technology(character()), "auto")
  expect_equal(cs_diag_occupations_parse_technology(c("--x=1", "--technology=grid")), "grid")
  expect_error(cs_diag_occupations_parse_technology("--technology=../grid"))
})

test_that("occupations specs are checked and the repo specs are complete", {
  expect_true(any(grepl("missing c2.industries", cs_diag_occupations_spec_check(list(technology = "x")))))
  bad <- list(technology = "x", column_tag = "x", c1 = list(focal_industries = "1"),
              c2 = list(industries = c("1", "2"), occupations = c("17-2071", "1720"), short_labels = list("1" = "a")),
              c3 = list(industries = "1", highlight = list()), c4 = list(focal_indp = "1", file = "f"),
              c6 = list(groups = list(list(group = "g", indp = "1")), focal_group = "h"),
              relatedness = list(agreement_focals = "s", chart_focal = "s"), c8 = list(focal_industries = "1", file = "f"))
  pr <- cs_diag_occupations_spec_check(bad)
  expect_true(any(grepl("short_labels lacks 2", pr))); expect_true(any(grepl("focal_group", pr))); expect_true(any(grepl("not SOC: 1720", pr)))
  for (tech in c("auto", "grid")) {
    f <- file.path(cs_root, "config", "capability_space", "technologies", tech, "occupations.yml")
    expect_true(file.exists(f))
    sp <- yaml::read_yaml(f)
    expect_equal(cs_diag_occupations_spec_check(sp), character(0))
    expect_equal(sp$technology, tech)
  }
  auto <- yaml::read_yaml(file.path(cs_root, "config", "capability_space", "technologies", "auto", "occupations.yml"))
  expect_equal(auto$column_tag, "auto")             # committed auto column names (auto_share, emp_auto) unchanged
  expect_equal(auto$output_subdir, "")
})

test_that("activity capabilities, history groups and shared-vector drops", {
  m <- list(activities = list(list(id = "A1", requires = list(list(cap = "CAP-B"), list(cap = "CAP-A"))),
                              list(id = "A2", requires = list(list(cap = "CAP-A"), list(nature = "x")))))
  expect_equal(cs_diag_occupations_activity_capabilities(m), c("CAP-A", "CAP-B"))
  g <- cs_diag_occupations_hist_groups(list(list(group = "Focal", indp = "3490"), list(group = "All", indp = "MFG")),
                                       c("0170", "1070", "3490", "3990", "4070"), 2024)
  expect_equal(g$indp[g$group == "All"], c("1070", "3490", "3990"))
  expect_equal(g$indp[g$group == "Focal"], "3490")
  expect_true(all(g$year == 2024))
  ids <- c("auto_vehicles", "auto_bodies", "auto_parts", "grid_equipment", "aerospace")
  S <- matrix(1, 5, 5, dimnames = list(ids, ids))
  sh <- c("auto_vehicles", "auto_bodies", "auto_parts")
  expect_equal(rownames(cs_diag_occupations_drop_shared(S, "auto_vehicles", sh, "auto_parts")), c("auto_vehicles", "grid_equipment", "aerospace"))
  expect_equal(rownames(cs_diag_occupations_drop_shared(S, "grid_equipment", sh, "auto_parts")), c("auto_parts", "grid_equipment", "aerospace"))
})

test_that("location quotient is NA when the reference share is zero", {
  expect_equal(cs_diag_occupations_lq(10, 100, 5, 1000), 20)
  expect_true(is.na(cs_diag_occupations_lq(10, 100, 0, 1000)))
})
