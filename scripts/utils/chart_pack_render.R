# Shared NEIS-card renderer for the chart-pack scripts (scripts/56 subsidy value, scripts/58 policy strength). IO:
# registers fonts and writes PNG cards and their data. Source after R/chart_of_day/cod_card.R.
#
#   cp <- chart_pack_renderer(out_dir, eyebrow = "...")   # registers Roboto from OPSI_FONT_DIR if present (else Arial)
#   cp$render(id, plot, body_h, title, subtitle, notes, data, label)   # -> list(png, width_in, height_in)

CHART_PACK_INK <- c(primary = "#111827", secondary = "#374151", muted = "#6b7280", grid = "#e5e7eb", faint = "#f3f4f6",
                    surface = "#ffffff", hairline = "#d1d5db", placeholder = "#9ca3af")

chart_pack_fonts <- function(font_dir = Sys.getenv("OPSI_FONT_DIR", "")) {
  roboto <- file.path(font_dir, paste0("Roboto-", c("Regular", "Bold", "Italic", "Medium"), ".ttf"))
  if (nzchar(font_dir) && all(file.exists(roboto))) {
    systemfonts::register_font("Roboto", plain = roboto[1], bold = roboto[2], italic = roboto[3], bolditalic = roboto[2])
    systemfonts::register_font("Roboto Medium", plain = roboto[4], bold = roboto[2])
    return(c(family = "Roboto", medium = "Roboto Medium"))
  }
  message("OPSI_FONT_DIR has no Roboto files: cards use Arial")
  c(family = "Arial", medium = "Arial")
}

chart_pack_renderer <- function(out_dir, eyebrow, ink = CHART_PACK_INK, fonts = chart_pack_fonts()) {
  dir.create(file.path(out_dir, "data"), recursive = TRUE, showWarnings = FALSE)
  render <- function(id, plot, body_h, title, subtitle, notes, data, label) {
    ragg::agg_capture(width = COD_CARD$width, height = 16, units = "in", res = 72)
    card <- tryCatch({
      b <- cod_card_body(plot, body_h)
      cod_card(b$grob, b$height, title, subtitle, notes, ink = ink, family = fonts[["family"]], family_medium = fonts[["medium"]],
               eyebrow = eyebrow, label = label)
    }, finally = grDevices::dev.off())
    f <- file.path(out_dir, paste0(id, ".png"))
    ragg::agg_png(f, width = card$width, height = card$height, units = "in", res = 300, background = ink[["surface"]])
    grid::grid.draw(card$grob); grDevices::dev.off()
    utils::write.csv(data, file.path(out_dir, "data", paste0(id, ".csv")), row.names = FALSE)
    message(sprintf("%s: %.2f x %.2f in", id, card$width, card$height))
    list(png = basename(f), width_in = card$width, height_in = card$height)
  }
  list(render = render, ink = ink, family = fonts[["family"]], medium = fonts[["medium"]])
}
