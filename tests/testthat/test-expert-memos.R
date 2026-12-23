# Expert review memos: the pure fact, document and lint functions (R/expert_memos/).

find_root <- function() {
  d <- normalizePath(getwd(), winslash = "/")
  while (!file.exists(file.path(d, "R", "expert_memos", "erm_doc.R")) && dirname(d) != d) d <- dirname(d)
  d
}
root <- find_root()
for (f in c("erm_data.R", "erm_facts.R", "erm_doc.R")) source(file.path(root, "R", "expert_memos", f))

test_that("choice labels follow posture, variant and deployment mode", {
  expect_equal(erm_choice_label(c("S", "C", "C", "C", "D", "D", "N"),
                                c(NA, "compete_preserve", "compete_catch_up", "compete_partner", "deploy_high", "deploy_diversify", NA),
                                c(NA, NA, NA, NA, "deploy_high", "watch", NA)),
               c("Secure", "Preserve", "Catch Up", "Partner", "High deployment priority", "Watch", "Not assessed"))
})

test_that("shares round half-up and switch precision below ten percent", {
  expect_equal(erm_fmt_pct(c(0.845, 0.0645, 0, 0.0003, NA)), c("85%", "6.5%", "0%", "<0.1%", NA))
  expect_equal(erm_fmt_score(c(0.925, 0.115)), c("93", "12"))
  expect_equal(erm_fmt_usd(c(2.82e9, 1.5e11, 4.2e7)), c("US$2.8 billion", "US$150 billion", "US$42.0 million"))
  expect_equal(erm_and(c("Australia", "Canada", "Chile")), "Australia, Canada and Chile")
})

fx <- erm_fact(c("a.one", "a.two", "a.txt"), c(0.5, 0.25, NA), c("50%", "25%", "the United States"), source = c("cim", "cim", "posture"),
               basis = c("observed", "announced", "classification"))
srcs <- data.frame(id = c("cim", "posture"), text = c("Clean Investment Monitor.", "Explorer choices."), stringsAsFactors = FALSE)

test_that("fact tokens fill, modify and report missing keys", {
  r <- erm_fill("A {{a.one}} share for {{a.txt|cap}} and {{a.none}}.", fx)
  expect_equal(r$text, "A 50% share for The United States and [[MISSING a.none]].")
  expect_equal(r$keys, c("a.one", "a.txt"))
  expect_equal(r$missing, "a.none")
})

test_that("resolve numbers references by first use and attaches them per paragraph and table", {
  src <- c("---", "subtitle: Test", "---", "## A. One", "", "Share is {{a.one}} for {{a.txt}}.", "",
           "| x | y |", "|---|---|", "| {{a.one}} | z |", "", "- item with a method claim [[src:posture]]")
  res <- erm_resolve(src, fx, srcs, function(spec, n) stop("no exhibits here"))
  expect_equal(res$front$subtitle, "Test")
  expect_equal(res$refs$id, c("cim", "posture"))
  expect_true(any(grepl("Share is 50% for the United States. [1, 2]", res$md, fixed = TRUE)))
  expect_true(any(grepl("Sources: [1]", res$md, fixed = TRUE)))
  expect_true(any(grepl("method claim [2]", res$md, fixed = TRUE)))
})

test_that("exhibit blocks become numbered exhibits with generated captions", {
  src <- c("## A. One", "", "```exhibit", "type: stub", "headline: \"Up to {{a.one}}\"", "interpretation: \"Read it.\"", "```", "")
  render <- function(spec, n) list(file = "figures/X-E1.png", file_svg = "figures/X-E1.svg", alt = "alt", units = "share",
                                   year = "2025", definitions = "Defs.", sources = "cim", keys = character())
  res <- erm_resolve(src, fx, srcs, render)
  expect_length(res$exhibits, 1)
  expect_true(any(grepl("**Exhibit 1. Up to 50%**", res$md, fixed = TRUE)))
  expect_true(any(grepl("Source: [1]", res$md, fixed = TRUE)))
})

test_that("lint flags stray numbers, unqualified announced values and missing sections", {
  src <- c("## A. One", "", "Capacity reaches {{a.two}} and 42 widgets.", "")
  res <- erm_resolve(src, fx, srcs, function(spec, n) NULL)
  lint <- erm_lint(res, fx, list(banned = list("upstream"), avoid = list("leverage")), erm_basis_unqualified(src, fx))
  st <- stats::setNames(lint$status, lint$check)
  expect_equal(st[["every {{key}} resolves"]], "PASS")
  expect_equal(st[["no number in prose without a fact"]], "WARN")
  expect_match(lint$note[lint$check == "no number in prose without a fact"], "42")
  expect_equal(st[["announced and projected values are worded as such"]], "WARN")
  expect_equal(st[["sections A to F present"]], "FAIL")
  ok <- erm_basis_unqualified(c("Announced projects would reach {{a.two}}."), fx)
  expect_length(ok, 0)
})

test_that("the Word structure keeps headings, tables, images and small caption spans", {
  ast <- erm_ast(c("## A. Head", "", "Text **bold**.", "", "| a | b |", "|---|---|", "| 1 | 2 |", "", "![alt](figures/x.png)", "",
                   "<span class=\"exnote\">Note.</span>"))
  types <- vapply(ast, `[[`, "", "type")
  expect_equal(types, c("heading", "p", "table", "p", "p"))
  expect_true(isTRUE(ast[[2]]$runs[[2]]$b))
  expect_equal(ast[[4]]$runs[[1]]$img, "figures/x.png")
  expect_true(isTRUE(ast[[5]]$runs[[1]]$small))
})
