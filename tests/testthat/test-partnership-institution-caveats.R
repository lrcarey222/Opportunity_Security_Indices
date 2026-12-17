# Dated caveats on time-limited authorities in the memos' "Financing lanes" line (handbook review P02/I03):
# pm_institution_caveats() and the institution_caveats block of config/partnership_memos.yml.

ic_root <- normalizePath(test_path("..", ".."), winslash = "/", mustWork = TRUE)
source(file.path(ic_root, "R", "partnerships", "pm_memo.R"), local = TRUE)
ic_cfg <- yaml::read_yaml(file.path(ic_root, "config", "partnership_memos.yml"))

test_that("the config dates the EXIM charter and DPA Title III caveats on institutions the memos list", {
  cav <- ic_cfg[["institution_caveats"]]
  expect_true(length(cav) >= 2)
  ab <- vapply(cav, function(z) z[["abbreviation"]], "")
  expect_setequal(intersect(ab, c("EXIM", "DoW OSC")), c("EXIM", "DoW OSC"))
  for (z in cav) {
    expect_match(as.character(z[["as_of"]]), "^\\d{4}-\\d{2}-\\d{2}$")
    expect_true(nzchar(z[["text"]]))
  }
  inst <- utils::read.csv(file.path(ic_root, "data", "reference", "partnership_evidence", "institutions.csv"), stringsAsFactors = FALSE)
  for (z in cav) expect_true(any(inst$abbreviation == z[["abbreviation"]] & inst$iso3 == z[["iso3"]]), info = z[["abbreviation"]])
  expect_match(cav[[which(ab == "EXIM")]][["text"]], "635f")
  expect_match(cav[[which(ab == "DoW OSC")]][["text"]], "H.R. 1520", fixed = TRUE)
})

test_that("pm_institution_caveats names only the listed institutions of the listed economies", {
  cav <- list(list(abbreviation = "EXIM", iso3 = "USA", as_of = "2026-12-15", text = "lapses 31 December 2026."),
              list(abbreviation = "DoW OSC", iso3 = "USA", as_of = "2026-12-15", text = "extension pending"))
  expect_identical(pm_institution_caveats(c("DOE LPO", "DFC"), "USA", cav), "")
  expect_identical(pm_institution_caveats(character(), "USA", cav), "")
  expect_identical(pm_institution_caveats("EXIM", "USA", NULL), "")
  expect_identical(pm_institution_caveats("EXIM", "KOR", cav), "")
  one <- pm_institution_caveats(c("DOE LPO", "EXIM"), c("USA", "JPN"), cav)
  expect_identical(one, " Time-limited authority (checked 2026-12-15): EXIM: lapses 31 December 2026.")
  two <- pm_institution_caveats(c("EXIM", "DoW OSC"), "USA", cav)
  expect_match(two, "EXIM: lapses 31 December 2026; DoW OSC: extension pending.$")
  expect_false(grepl("KEXIM", pm_institution_caveats("KEXIM", "KOR", cav)))
})

test_that("each caveat cites its own statutory source, and DoW OSC names the DPA awards, not OSC lending", {
  cav <- ic_cfg[["institution_caveats"]]
  for (z in cav) expect_true(nzchar(z[["src"]][["id"]] %||% ""), info = z[["abbreviation"]])
  two <- pm_institution_caveats(c("EXIM", "DoW OSC"), "USA", cav)
  expect_match(two, "[External STAT-EXIM-635F, verified]", fixed = TRUE)
  expect_match(two, "[External STAT-DPA-HR1520, partial]", fixed = TRUE)
  expect_match(two, "DoW (DPA Title III awards; OSC lending rests on 10 U.S.C. 149", fixed = TRUE)
  expect_false(grepl("DoW OSC:", two, fixed = TRUE))
  ev <- data.frame(evidence_id = "E01", name = "x", source = "y", url = "", access_date = "2026-11-06", publication_date = "",
                   verification = "verified", countries = "USA|JPN", stringsAsFactors = FALSE)
  ev2 <- pm_add_caveat_evidence(ev, cav)
  expect_setequal(ev2$evidence_id, c("E01", "STAT-EXIM-635F", "STAT-DPA-HR1520"))
  expect_identical(names(ev2), names(ev))
  expect_identical(nrow(pm_add_caveat_evidence(ev2, cav)), nrow(ev2))
  expect_match(ev2$source[ev2$evidence_id == "STAT-EXIM-635F"], "12 U.S.C. 635f", fixed = TRUE)
})
