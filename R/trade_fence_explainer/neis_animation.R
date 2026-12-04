# Animated NEIS cards for social posts (LinkedIn): 1080 x 1350 px (4:5, the mobile-feed shape), the Chart of the Day
# frame of neis_card.R at a fixed height, the chart animated inside it. 5.4 inches wide at 200 dpi, so the chart type
# is about 1.2 times the static cards'. Pure: frame specs, easing and the card; scripts/trade_fence_explainer/
# 15_animate_carousel.R renders the frames and encodes MP4/GIF. Each chart's frames come from tfe_anim_<key>(d, t, family)
# (anim_<key>.R): t runs from 0 (start) to 1 (the finished chart) and the same t always gives the same frame.

TFE_SOCIAL <- utils::modifyList(TFE_CARD, list(width = 5.4, height = 6.75, dpi = 200, fps = 24, anim_seconds = 6,
                                               hold_seconds = 2.5, title_pt = 15.5, sub_pt = 9.4, foot_pt = 6.6))

# Easing and timing helpers (vectorised over t).
tfe_clamp01 <- function(x) pmin(pmax(x, 0), 1)
tfe_ease <- function(t) { t <- tfe_clamp01(t); ifelse(t < 0.5, 4 * t^3, 1 - (-2 * t + 2)^3 / 2) }  # cubic in-out
tfe_ease_out <- function(t) { t <- tfe_clamp01(t); 1 - (1 - t)^3 }
# progress of a step that runs from a to b on the 0-1 clock
tfe_phase <- function(t, a, b) tfe_clamp01((t - a) / (b - a))
# progress of item i of n when the items start one after another, each taking `d` of the window [a, b]
tfe_stagger <- function(t, i, n, a = 0, b = 1, d = 0.35) {
  start <- a + (i - 1) / max(n - 1, 1) * (b - a) * (1 - d)
  tfe_phase(t, start, start + (b - a) * d)
}

# The first n sentences of a subtitle (a sentence ends with a full stop before a capital), for the shorter social text.
tfe_first_sentences <- function(x, n) {
  s <- strsplit(x, "(?<=\\.)\\s+(?=[A-Z])", perl = TRUE)[[1]]
  paste(utils::head(s, n), collapse = " ")
}

# A chart frame (ggplot or grob) as the card body: no title/subtitle/caption, trimmed top/bottom margins, transparent
# outer background so the card's ground shows.
tfe_social_body <- function(x) {
  if (!inherits(x, "ggplot")) return(x)
  ggplot2::ggplotGrob(x + ggplot2::labs(title = NULL, subtitle = NULL, caption = NULL) +
                        ggplot2::theme(plot.margin = ggplot2::margin(4, 14, 2, 12),
                                       plot.background = ggplot2::element_rect(fill = NA, colour = NA)))
}

# The social card at the fixed size: the frame of tfe_card() with the chart given whatever height the text leaves.
# Measures text on the current device (open a ragg device first). Returns list(grob, width, height, body_h).
tfe_social_card <- function(body, title, subtitle, notes, ink, family = "", family_medium = family, eyebrow = "", label = "",
                            spec = TFE_SOCIAL) {
  chrome <- tfe_card(grid::nullGrob(), 0, title, subtitle, notes, ink = ink, family = family, family_medium = family_medium,
                     eyebrow = eyebrow, label = label, spec = spec)
  body_h <- spec$height - chrome$height
  cd <- tfe_card(tfe_social_body(body), body_h, title, subtitle, notes, ink = ink, family = family, family_medium = family_medium,
                 eyebrow = eyebrow, label = label, spec = spec)
  cd$body_h <- body_h
  cd
}
