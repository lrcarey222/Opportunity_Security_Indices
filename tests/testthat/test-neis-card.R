repo_root <- testthat::test_path("..", "..")
for (f in c("explainer_charts.R", "trade_overview_charts.R", "regression_charts.R", "neis_card.R"))
  source(file.path(repo_root, "R", "trade_fence_explainer", f))

test_that("the SVG path parser handles absolute, relative, implicit and smooth commands", {
  sp <- tfe_svg_path("M10,10h5v5l-5,0z")
  expect_length(sp, 1)
  expect_equal(unname(sp[[1]][, 1]), c(10, 15, 15, 10, 10))
  expect_equal(unname(sp[[1]][, 2]), c(10, 10, 15, 15, 10))
  sp2 <- tfe_svg_path("M0,0c0,10,10,10,10,0s10,-10,10,0M30,0l1,1,1,-1", n = 4)
  expect_length(sp2, 2)
  expect_equal(unname(sp2[[1]][nrow(sp2[[1]]), ]), c(20, 0))
  expect_equal(unname(sp2[[2]][, 1]), c(30, 31, 32))  # implicit lineto after l repeats
  logo <- lapply(TFE_LOGO_PATHS$d, tfe_svg_path)
  xy <- do.call(rbind, unlist(logo, recursive = FALSE))
  vb <- TFE_LOGO_VIEWBOX
  expect_true(all(xy[, 1] > vb[["x"]] - 2 & xy[, 1] < vb[["x"]] + vb[["w"]] + 2))
  expect_true(all(xy[, 2] > vb[["y"]] - 2 & xy[, 2] < vb[["y"]] + vb[["h"]] + 2))
})

test_that("card notes carry the NEIS credit and labels come from the chart registry titles", {
  expect_equal(tfe_card_notes(c("Note.", "Sources: A; B")), c("Note.", "Sources: A; B. Chart: NEIS\u00a0Center."))
  expect_equal(tfe_card_notes("Only a note."), c("Only a note.", "Chart: NEIS\u00a0Center."))
  expect_equal(tfe_card_notes("Line one\nSource: X."), c("Line one", "Source: X. Chart: NEIS\u00a0Center."))
  expect_equal(tfe_card_label("3. The fence has risen"), "Chart 3")
  expect_equal(tfe_card_label("2b. Policy timeline"), "Chart 2b")
  expect_equal(tfe_card_label("Social: verdict summary"), "Social graphic")
  expect_equal(tfe_card_label("Analysis: fence change"), "Analysis")
  expect_equal(tfe_card_label("untitled"), "")
})

test_that("text on fills follows the fill and reproduces the white-ground choices", {
  expect_equal(unname(tfe_text_on(c("#016787", "#43a8d0", "#5cbfe8", "#e3f3fb", "#b4e7fe"))),
               c("#ffffff", "#ffffff", "#111827", "#111827", "#111827"))
  expect_equal(unname(tfe_text_on("#e3f3fb", dark = "#6b7280")), "#6b7280")
})

test_that("every palette has the same constants on both grounds, all valid colours", {
  for (pf in list(tfe_palette_explainer, tfe_palette_overview, tfe_palette_regression)) {
    w <- pf("white"); b <- pf("blue")
    expect_identical(names(w), names(b))
    cols <- function(p) unlist(lapply(p, function(x) if (is.data.frame(x)) unlist(x[vapply(x, function(v) any(grepl("^#", v)), logical(1))]) else x[grepl("^#", x)]))
    expect_true(all(!is.na(grDevices::col2rgb(c(cols(w), cols(b)), alpha = TRUE))))
  }
  expect_identical(tfe_palette_explainer("white")$TFE_INK, tfe_ink("white"))
  expect_identical(tfe_palette_explainer("blue")$TFE_INK[["surface"]], "#001f3e")
  # the white palette is what the constants hold after sourcing (the originals are drawn from it)
  expect_identical(TFE_BLOC, tfe_palette_explainer("white")$TFE_BLOC)
  expect_identical(TFE_TRI_BINS, tfe_palette_explainer("white")$TFE_TRI_BINS)
})

test_that("a card stacks header, chart and footer and grows with its text", {
  skip_if_not_installed("ragg")
  ragg::agg_capture(width = 6.5, height = 6, units = "in", res = 72)
  on.exit(grDevices::dev.off(), add = TRUE)
  p <- ggplot2::ggplot(data.frame(x = 1:3, y = 1:3), ggplot2::aes(x, y)) + ggplot2::geom_point() +
    ggplot2::labs(title = "A headline", subtitle = "A subtitle", caption = "A note.\nSource: somewhere.")
  b <- tfe_card_body(p, 4)
  expect_true(b$height > 0 && b$height < 4)
  expect_equal(b$title, "A headline")
  short <- tfe_card(b$grob, b$height, b$title, b$subtitle, b$caption, ink = tfe_ink("blue"), eyebrow = "Series", label = "Chart 1")
  long <- tfe_card(b$grob, b$height, b$title, paste(rep("A much longer subtitle that has to wrap.", 8), collapse = " "), b$caption,
                   ink = tfe_ink("white"), eyebrow = "Series", label = "Chart 1")
  expect_equal(short$width, 6.5)
  expect_true(short$height > b$height + 1)
  expect_true(long$height > short$height)
  expect_s3_class(short$grob, "gTree")
})

test_that("a square card body gives the scatter panel equal x and y lengths", {
  skip_if_not_installed("ragg")
  ragg::agg_capture(width = 6.5, height = 6, units = "in", res = 72)
  on.exit(grDevices::dev.off(), add = TRUE)
  p <- ggplot2::ggplot(data.frame(x = 1:3, y = 1:3), ggplot2::aes(x, y)) + ggplot2::geom_point() + ggplot2::labs(title = "T")
  wide <- tfe_card_body(p, 3)
  sq <- tfe_card_body(p, 3, square = TRUE)
  expect_true(sq$height > wide$height)
  ws <- sq$grob$widths; hs <- sq$grob$heights
  panel_w <- 6.5 - sum(grid::convertWidth(ws[grid::unitType(ws) != "null"], "in", valueOnly = TRUE))
  panel_h <- sq$height - sum(grid::convertHeight(hs[grid::unitType(hs) != "null"], "in", valueOnly = TRUE))
  expect_equal(panel_w, panel_h, tolerance = 1e-6)
})
