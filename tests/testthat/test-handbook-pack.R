repo_root <- normalizePath(test_path("..", ".."), winslash = "/", mustWork = TRUE)
source(file.path(repo_root, "R", "handbook", "hb_style.R"))
source(file.path(repo_root, "R", "handbook", "hb_assemble.R"))

test_that("hb_figure validates ids, status and verification", {
  ok <- hb_figure("FIG-S01", NULL, NULL, "t", "s", "q?", "u", "2024", "src", "", "repository_computed", "e", "",
                  status = "unavailable")
  expect_equal(ok$status, "unavailable")
  expect_error(hb_figure("FIG-X01", NULL, NULL, "t", "s", "q", "u", "p", "src", "", "repository_computed", "e", "",
                         status = "unavailable"))
  expect_error(hb_figure("FIG-S01", NULL, NULL, "t", "s", "q", "u", "p", "src", "", "verified", "e", "",
                         status = "unavailable"))
  expect_error(hb_figure("FIG-S01", NULL, NULL, "t", "s", "q", "u", "p", "src", "", "repository_computed", "e", ""))
})

test_that("sources dedupe by URL and ids are remapped", {
  src <- hb_rows(HB_SRC_COLS, src_id = c("SRC-1000", "SRC-3000", "SRC-3001"),
                 url = c("https://www.gao.gov/x/", "http://gao.gov/x", ""), title = c("A", "A dup", "B"))
  dd <- hb_dedupe_sources(src)
  expect_equal(dd$sources$src_id, c("SRC-1000", "SRC-3001"))
  expect_equal(hb_remap_ids(c("SRC-3000;SRC-3001", ""), dd$alias), c("SRC-1000;SRC-3001", ""))
})

test_that("integrity flags missing references and the fragment binder finds duplicate ids", {
  f <- hb_rows(HB_FACT_COLS, fact_id = c("FACT-1000", "FACT-1001"), primary_source_id = c("SRC-1000", "SRC-9"),
               source_location = c("p. 3", ""))
  s <- hb_rows(HB_SRC_COLS, src_id = "SRC-1000")
  ex <- hb_rows(HB_EXHIBIT_COLS, exhibit_id = "FIG-S01", fact_ids = "FACT-1000;FACT-2000")
  ev <- hb_empty(HB_EVID_COLS)
  ig <- hb_integrity(f, ev, s, ex)
  expect_equal(ig$n_missing[ig$check == "facts.primary_source_id -> sources"], 1)
  expect_equal(ig$n_missing[ig$check == "exhibits.fact_ids -> facts"], 1)
  expect_equal(ig$n_missing[ig$check == "facts without a source location"], 1)
  b <- hb_bind_fragments(list(a = f, b = f[1, ]), HB_FACT_COLS)
  expect_equal(b$dup_ids, "FACT-1000")
})

test_that("BibTeX keys are unique and headings demote outside code fences", {
  s <- hb_rows(HB_SRC_COLS, src_id = c("SRC-1", "SRC-2"), bibtex_key = c("gao2024", "gao2024"), title = c("x & y", "z"),
               type = c("report", "article"))
  b <- hb_bibtex(s)
  expect_equal(anyDuplicated(b$keys), 0L)
  expect_match(b$text, "x \\\\& y")
  expect_equal(hb_demote(c("# A", "```", "# code", "```", "## B")), c("## A", "```", "# code", "```", "### B"))
})
